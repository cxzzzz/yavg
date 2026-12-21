package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, Node, Payload}
import yavg.rtl.lib.pipeline.{CtrlLink, LinkBuilder}

/** Word-interleaved multi-bank shared memory natively attached to a SimdBus.
  *
  * Built as a 2-stage pipeline (`bankCtrl >-> rspNode`). Each bank serves one row per cycle:
  * reads broadcast to all active lanes matching `(bank, row)`, while writes commit one lane per
  * bank per cycle and replay remaining conflicting lanes via `duplicateWhen`.
  */
class MultiBankMem(
    val memSize: BigInt,
    val bankNum: Int,
    val p: SimdBusParameter
) extends Component {
  private val wordShift = p.wordAlignShift
  private val memAddrWidth = log2Up(memSize)
  private val bankIdxWidth = log2Up(bankNum)
  private val bankSize = memSize / bankNum
  private val bankWords = (bankSize / p.byteCount).toInt
  private val rowIdxWidth = log2Up(bankWords)

  require(isPow2(memSize) && memAddrWidth <= p.addressWidth)
  require(isPow2(bankNum))

  val io = new Bundle {
    val bus = slave(SimdBus(p))
  }

  val banks = Seq.fill(bankNum)(Mem(Bits(p.dataWidth bits), bankWords))

  private case class RspMeta() extends Bundle {
    val source = UInt(p.sourceWidth bits)
    val context = Bits(p.contextWidth bits)
    val laneMask = Bits(p.laneCount bits)
    val bankIdx = Vec.fill(p.laneCount)(UInt(bankIdxWidth bits))
  }

  private val pipeline = new Area with LinkBuilder {
    val bankCtrl = CtrlLink()
    val rspNode = Node()
    bankCtrl >-> rspNode

    val inCmd = Payload(SimdBusCmd(p))
    val rspMeta = Payload(RspMeta())

    val remainingMask = Reg(Bits(p.laneCount bits)) init 0

    bankCtrl.up.driveFrom(io.bus.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    val bankReadData = Vec.fill(bankNum)(Bits(p.dataWidth bits))

    val access = new bankCtrl.Area {
      val cmd = this(inCmd)
      val activeMask = Mux(remainingMask === 0, cmd.laneMask, remainingMask)

      when(isValid) {
        assert(cmd.laneMask.orR, "MultiBankMem received empty laneMask")
      }

      val rowIdxs = Vec.fill(p.laneCount)(UInt(rowIdxWidth bits))
      val bankIdxs = Vec.fill(p.laneCount)(UInt(bankIdxWidth bits))
      for (i <- 0 until p.laneCount) {
        val byteOff = UInt(wordShift bits)
        (rowIdxs(i), bankIdxs(i), byteOff) := cmd.address(i)(memAddrWidth - 1 downto 0)
        when(isValid && activeMask(i)) {
          assert(byteOff === 0, "MultiBankMem requires word-aligned accesses")
        }
      }

      val bankMatched = Vec.tabulate(bankNum) { b =>
        val reqMask = Vec.tabulate(p.laneCount) { i =>
          activeMask(i) && (bankIdxs(i) === b)
        }.asBits
        val bankActive = reqMask.orR
        val winnerOh = OHMasking.first(reqMask)
        val bankRow = MuxOH(winnerOh, rowIdxs)
        val readMatched = Vec.tabulate(p.laneCount)(i => reqMask(i) && (rowIdxs(i) === bankRow)).asBits
        val matched = Mux(cmd.isWrite, winnerOh, readMatched)

        banks(b).write(
          address = bankRow,
          data = MuxOH(winnerOh, cmd.data),
          enable = down.isFiring && bankActive && cmd.isWrite,
          mask = MuxOH(winnerOh, cmd.mask)
        )
        // Gating readSync with down.isFiring freezes BRAM outputs in lockstep with StageLink on rsp stall.
        bankReadData(b) := banks(b).readSync(
          address = bankRow,
          enable = down.isFiring && bankActive && !cmd.isWrite
        )
        matched
      }

      val servedMask = bankMatched.reduce(_ | _)
      val nextRemaining = activeMask & ~servedMask

      val meta = this(rspMeta)
      meta.assignSomeByName(cmd)
      meta.laneMask.allowOverride := servedMask
      meta.bankIdx := bankIdxs

      duplicateWhen(nextRemaining.orR)

      when(down.isFiring) {
        remainingMask := nextRemaining
      }
    }

    rspNode.driveTo(io.bus.rsp) { (dst, node) =>
      val meta = node(rspMeta)
      dst.assignSomeByName(meta)
      for (i <- 0 until p.laneCount) {
        dst.data(i) := bankReadData(meta.bankIdx(i))
      }
    }

    Builder(collectedLinks.toSeq)
  }
}
