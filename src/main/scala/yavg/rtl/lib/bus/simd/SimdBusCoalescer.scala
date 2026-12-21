package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.misc.pipeline.{Builder, Node, Payload}
import yavg.rtl.lib.SlotPool
import yavg.rtl.lib.pipeline.{CtrlLink, LinkBuilder}

/** Coalesces same-line lanes of a SimdBus request into wide single-beat BMB transactions.
  *
  * Built as a 2-stage command pipeline (`groupCtrl >> packCtrl >-> cmdOutNode`):
  * - `groupCtrl` groups active lanes by aligned `outDataWidth` line address and splits multi-line
  *   requests across cycles via `duplicateWhen`.
  * - `packCtrl` allocates a tracking slot, merges same-line byte writes, and emits a wide BMB beat.
  */
class SimdBusCoalescer(
    val inParam: SimdBusParameter,
    val outDataWidth: Int,
    val maxPending: Int = 16
) extends Component {
  private val inWordBytes = inParam.byteCount
  private val outBeatBytes = outDataWidth / 8
  private val wordsPerBeat = outDataWidth / inParam.dataWidth
  private val wordShift = inParam.wordAlignShift
  private val lineShift = log2Up(outBeatBytes)
  private val wordOffWidth = log2Up(wordsPerBeat)
  private val lineAddrWidth = inParam.addressWidth - lineShift

  require(
    outDataWidth >= inParam.dataWidth && isPow2(outDataWidth),
    s"outDataWidth ($outDataWidth) must be a power of 2 >= ${inParam.dataWidth}"
  )
  require(maxPending >= 2, s"maxPending must be at least 2, got $maxPending")

  val outParam: BmbParameter = BmbAccessParameter(inParam.addressWidth, outDataWidth)
    .addSources(
      inParam.sourceCount,
      BmbSourceParameter(
        contextWidth = log2Up(maxPending),
        lengthWidth = log2Up(outBeatBytes),
        alignment = BmbParameter.BurstAlignement.LENGTH,
        canRead = true,
        canWrite = true,
        canMask = true,
        maximumPendingTransaction = maxPending
      )
    )
    .toBmbParameter()

  val io = new Bundle {
    val input = slave(SimdBus(inParam))
    val output = master(Bmb(outParam))
  }

  private val tracker = new Area {
    case class SlotEntry() extends Bundle {
      val laneMask = Bits(inParam.laneCount bits)
      val wordOff = Vec.fill(inParam.laneCount)(UInt(wordOffWidth bits))
      val origContext = Bits(inParam.contextWidth bits)
    }

    val slotPool = SlotPool(maxPending)
    val entries = Vec.fill(maxPending)(Reg(SlotEntry()))
  }

  private case class GroupMeta() extends Bundle {
    val lineAddr = UInt(lineAddrWidth bits)
    val acceptMask = Bits(inParam.laneCount bits)
    val wordOffs = Vec.fill(inParam.laneCount)(UInt(wordOffWidth bits))
  }

  private val cmdArea = new Area with LinkBuilder {
    val groupCtrl, packCtrl = CtrlLink()
    val cmdOutNode = Node()
    groupCtrl >> packCtrl >-> cmdOutNode

    val inCmd = Payload(SimdBusCmd(inParam))
    val groupMeta = Payload(GroupMeta())
    val outCmd = Payload(Fragment(BmbCmd(outParam)))

    val remainingMask = Reg(Bits(inParam.laneCount bits)) init 0

    groupCtrl.up.driveFrom(io.input.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    val group = new groupCtrl.Area {
      val cmd = this(inCmd)
      val activeMask = Mux(remainingMask === 0, cmd.laneMask, remainingMask)

      when(isValid) {
        assert(cmd.laneMask.orR, "SimdBusCoalescer received empty laneMask")
      }

      val lineAddrs = Vec.fill(inParam.laneCount)(UInt(lineAddrWidth bits))
      val wordOffs = Vec.fill(inParam.laneCount)(UInt(wordOffWidth bits))
      for (i <- 0 until inParam.laneCount) {
        val byteOff = UInt(wordShift bits)
        (lineAddrs(i), wordOffs(i), byteOff) := cmd.address(i)
        when(isValid && activeMask(i)) {
          assert(byteOff === 0, "SimdBusCoalescer requires word-aligned lane addresses")
        }
      }

      val leaderOh = OHMasking.first(activeMask)
      val leaderLineAddr = MuxOH(leaderOh, lineAddrs)

      val acceptMask = Vec.tabulate(inParam.laneCount)(i => activeMask(i) && (lineAddrs(i) === leaderLineAddr)).asBits
      val nextRemaining = activeMask & ~acceptMask

      val meta = this(groupMeta)
      meta.lineAddr := leaderLineAddr
      meta.acceptMask := acceptMask
      meta.wordOffs := wordOffs

      duplicateWhen(nextRemaining.orR)

      when(down.isFiring) {
        remainingMask := nextRemaining
      }
    }

    val pack = new packCtrl.Area {
      val cmd = this(inCmd)
      val meta = this(groupMeta)

      val slotId = joinStream(tracker.slotPool.alloc)

      val laneByteData = Vec.tabulate(inParam.laneCount)(i => cmd.data(i).subdivideIn(8 bits))
      val outWords = Vec.fill(wordsPerBeat)(Vec.fill(inWordBytes)(Bits(8 bits)))
      val outWordMasks = Vec.fill(wordsPerBeat)(Bits(inWordBytes bits))

      for (w <- 0 until wordsPerBeat) {
        val laneHitWord = Vec.tabulate(inParam.laneCount) { i =>
          meta.acceptMask(i) && (meta.wordOffs(i) === w)
        }
        outWordMasks(w) := Vec
          .tabulate(inParam.laneCount)(i => cmd.mask(i).andMask(laneHitWord(i)))
          .reduce(_ | _)

        for (b <- 0 until inWordBytes) {
          val byteHit = Vec.tabulate(inParam.laneCount)(i => laneHitWord(i) && cmd.mask(i)(b)).asBits
          outWords(w)(b) := MuxOH(OHMasking.last(byteHit), laneByteData.map(_(b)))
        }
      }

      val bmbCmd = this(outCmd)
      when(cmd.isWrite) { bmbCmd.setWrite() } otherwise { bmbCmd.setRead() }
      bmbCmd.address := meta.lineAddr @@ U(0, lineShift bits)
      bmbCmd.length := outBeatBytes - 1
      bmbCmd.data := outWords.asBits
      bmbCmd.mask := outWordMasks.asBits
      bmbCmd.source := cmd.source
      bmbCmd.context := slotId.asBits
      bmbCmd.last := True

      when(down.isFiring) {
        tracker.entries(slotId).laneMask := meta.acceptMask
        tracker.entries(slotId).wordOff := meta.wordOffs
        tracker.entries(slotId).origContext := cmd.context
      }
    }

    cmdOutNode.driveTo(io.output.cmd) { (dst, node) =>
      dst := node(outCmd)
    }

    Builder(collectedLinks.toSeq)
  }

  private val rspArea = new Area {
    val rspSlotId = io.output.rsp.context.asUInt
    val entry = tracker.entries(rspSlotId)
    val words = io.output.rsp.data.subdivideIn(inParam.dataWidth bits)

    io.input.rsp.translateFrom(io.output.rsp) { (dst, src) =>
      dst.source := src.source
      dst.context := entry.origContext
      dst.laneMask := entry.laneMask
      for (i <- 0 until inParam.laneCount) {
        dst.data(i) := words(entry.wordOff(i))
      }
    }

    when(io.output.rsp.fire) {
      assert(io.output.rsp.isSuccess, "SimdBusCoalescer received BMB error response")
      tracker.slotPool.free(rspSlotId)
    }
  }
}
