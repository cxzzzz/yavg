package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

/** Word-interleaved multi-bank shared memory natively attached to a SimdBus. */
class MultiBankMem(
    val memSize: BigInt,
    val bankNum: Int,
    p: SimdBusParameter
) extends Component {
  private val wordShift = p.wordAlignShift
  private val memAddrWidth = log2Up(memSize)
  private val bankIdxWidth = log2Up(bankNum)
  private val bankSize = memSize / bankNum
  private val bankWords = (bankSize / p.byteCount).toInt
  private val rowIdxWidth = log2Up(bankWords)

  require(isPow2(bankNum), s"MultiBankMem bankNum ($bankNum) must be a power of 2")
  require(
    isPow2(memSize) && memSize >= BigInt(bankNum) * p.byteCount,
    s"MultiBankMem memSize ($memSize) must be a power of 2 >= ${bankNum * p.byteCount}"
  )

  val busParam: SimdBusParameter = p.copy(addressWidth = memAddrWidth)

  val io = new Bundle {
    val bus = slave(SimdBus(busParam))
  }

  val banks = Seq.fill(bankNum)(Mem(Bits(busParam.dataWidth bits), bankWords))

  private case class RspMeta() extends Bundle {
    val source = UInt(busParam.sourceWidth bits)
    val context = Bits(busParam.contextWidth bits)
    val laneMask = Bits(busParam.laneCount bits)
    val bankIdx = Vec.fill(busParam.laneCount)(UInt(bankIdxWidth bits))
  }

  private val pipeline = new PipelineArea {
    val prepNode, rspNode = Node()
    val bankCtrl = CtrlLink()
    prepNode >-> bankCtrl >-> rspNode

    val inCmd = Payload(SimdBusCmd(busParam))
    val rowEq = Payload(Vec.fill(busParam.laneCount)(Bits(busParam.laneCount bits)))
    val rspMeta = Payload(RspMeta())

    val isFirstBeat = RegInit(True)
    val remainingMask = Reg(Bits(busParam.laneCount bits)) init 0

    prepNode.driveFrom(io.bus.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    val bankReadData = Vec.fill(bankNum)(Bits(p.dataWidth bits))

    // Precompute pairwise row equality before bankCtrl so duplicateWhen's feedback loop has no comparators.
    val prep = new prepNode.Area {
      val cmd = this(inCmd)
      when(isValid) {
        assert(cmd.laneMask.orR, "MultiBankMem received empty laneMask")
      }

      val rowIdxs = Vec.fill(p.laneCount)(UInt(rowIdxWidth bits))
      for (i <- 0 until busParam.laneCount) {
        val bankIdx = UInt(bankIdxWidth bits)
        val byteOff = UInt(wordShift bits)
        (rowIdxs(i), bankIdx, byteOff) := cmd.address(i)
        when(isValid && cmd.laneMask(i)) {
          assert(byteOff === 0, "MultiBankMem requires word-aligned accesses")
        }
      }

      for (i <- 0 until busParam.laneCount; j <- i until busParam.laneCount) {
        val same = if (i == j) True else rowIdxs(i) === rowIdxs(j)
        this(rowEq)(i)(j) := same
        this(rowEq)(j)(i) := same
      }
    }

    val access = new bankCtrl.Area {
      val cmd = this(inCmd)
      val activeMask = Mux(isFirstBeat, cmd.laneMask, remainingMask)

      val rowIdxs = Vec.fill(p.laneCount)(UInt(rowIdxWidth bits))
      val bankIdxs = Vec.fill(p.laneCount)(UInt(bankIdxWidth bits))
      for (i <- 0 until busParam.laneCount) {
        val byteOff = UInt(wordShift bits)
        (rowIdxs(i), bankIdxs(i), byteOff) := cmd.address(i)
      }

      val bankMatched = Vec.tabulate(bankNum) { b =>
        val reqMask = Vec.tabulate(p.laneCount) { i =>
          activeMask(i) && (bankIdxs(i) === b)
        }.asBits
        val bankActive = reqMask.orR
        val winnerOh = OHMasking.first(reqMask)
        val bankRow = MuxOH(winnerOh, rowIdxs)
        val readMatched = Vec.tabulate(p.laneCount) { i =>
          reqMask(i) && MuxOH(winnerOh, this(rowEq)(i).asBools)
        }.asBits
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
        isFirstBeat := !nextRemaining.orR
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

    build()
  }
}
