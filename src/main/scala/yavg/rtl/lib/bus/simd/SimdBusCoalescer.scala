package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{CtrlArea, SlotPool}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

/** Coalesces same-line lanes of a SimdBus request into wide single-beat BMB transactions. */
class SimdBusCoalescer(
    val inParam: SimdBusParameter,
    val outDataWidth: Int,
    val maxPending: Int = 16
) extends Component {
  require(
    outDataWidth >= inParam.dataWidth && isPow2(outDataWidth),
    s"outDataWidth ($outDataWidth) must be a power of 2 >= ${inParam.dataWidth}"
  )
  require(maxPending >= 2, s"maxPending must be at least 2, got $maxPending")

  private val inWordBytes = inParam.byteCount
  private val outBeatBytes = outDataWidth / 8
  private val wordsPerBeat = outDataWidth / inParam.dataWidth
  private val wordShift = inParam.wordAlignShift
  private val lineShift = log2Up(outBeatBytes)
  private val wordOffWidth = log2Up(wordsPerBeat)
  private val lineAddrWidth = inParam.addressWidth - lineShift

  val outParam: BmbParameter = BmbAccessParameter(inParam.addressWidth, outDataWidth)
    .addSources(
      maxPending,
      BmbSourceParameter(
        contextWidth = 0,
        lengthWidth = log2Up(outBeatBytes),
        alignment = BmbParameter.BurstAlignement.LENGTH,
        canRead = true,
        canWrite = true,
        canMask = true,
        maximumPendingTransaction = 1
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
      val origSource = UInt(inParam.sourceWidth bits)
      val origContext = Bits(inParam.contextWidth bits)
    }

    val slotPool = SlotPool(maxPending)
    val entries = Vec.fill(maxPending)(Reg(SlotEntry()))
  }

  private val cmdArea = new PipelineArea {
    val eqNode, cmdOutNode = Node()
    val groupCtrl, packCtrl = CtrlLink()
    eqNode >-> groupCtrl >-> packCtrl >> cmdOutNode

    case class GroupMeta() extends Bundle {
      val lineAddr = UInt(lineAddrWidth bits)
      val acceptMask = Bits(inParam.laneCount bits)
      val wordOffs = Vec.fill(inParam.laneCount)(UInt(wordOffWidth bits))
    }

    val inCmd = Payload(SimdBusCmd(inParam))
    val lineEq = Payload(Vec.fill(inParam.laneCount)(Bits(inParam.laneCount bits)))
    val groupMeta = Payload(GroupMeta())
    val outCmd = Payload(Fragment(BmbCmd(outParam)))

    val isFirstBeat = RegInit(True)
    val remainingMask = Reg(Bits(inParam.laneCount bits)) init 0

    eqNode.driveFrom(io.input.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    // Precompute pairwise line equality before groupCtrl so duplicateWhen's feedback loop has no comparators.
    val eq = new eqNode.Area {
      val cmd = this(inCmd)
      when(isValid) {
        assert(cmd.laneMask.orR, "SimdBusCoalescer received empty laneMask")
      }

      val lineAddrs = Vec.fill(inParam.laneCount)(UInt(lineAddrWidth bits))
      for (i <- 0 until inParam.laneCount) {
        val wordOff = UInt(wordOffWidth bits)
        val byteOff = UInt(wordShift bits)
        (lineAddrs(i), wordOff, byteOff) := cmd.address(i)
        when(isValid && cmd.laneMask(i)) {
          assert(byteOff === 0, "SimdBusCoalescer requires word-aligned lane addresses")
        }
      }

      for (i <- 0 until inParam.laneCount; j <- i until inParam.laneCount) {
        val same = if (i == j) True else lineAddrs(i) === lineAddrs(j)
        this(lineEq)(i)(j) := same
        this(lineEq)(j)(i) := same
      }
    }

    val group = new groupCtrl.Area {
      val cmd = this(inCmd)
      val activeMask = Mux(isFirstBeat, cmd.laneMask, remainingMask)

      val lineAddrs = Vec.fill(inParam.laneCount)(UInt(lineAddrWidth bits))
      val wordOffs = Vec.fill(inParam.laneCount)(UInt(wordOffWidth bits))
      for (i <- 0 until inParam.laneCount) {
        val byteOff = UInt(wordShift bits)
        (lineAddrs(i), wordOffs(i), byteOff) := cmd.address(i)
      }

      val leaderOh = OHMasking.first(activeMask)
      val leaderLineAddr = MuxOH(leaderOh, lineAddrs)

      val acceptMask = Vec.tabulate(inParam.laneCount) { i =>
        activeMask(i) && MuxOH(leaderOh, this(lineEq)(i).asBools)
      }.asBits
      val nextRemaining = activeMask & ~acceptMask

      this(groupMeta).assign(lineAddr = leaderLineAddr, acceptMask = acceptMask, wordOffs = wordOffs)

      duplicateWhen(nextRemaining.orR)

      when(down.isFiring) {
        isFirstBeat := !nextRemaining.orR
        remainingMask := nextRemaining
      }
    }

    val pack = new packCtrl.Area {
      val cmd = this(inCmd)
      val meta = this(groupMeta)

      val slotId = get(tracker.slotPool.alloc)

      val laneByteData = Seq.tabulate(inParam.laneCount)(i => cmd.data(i).subdivideIn(8 bits))
      val outWords = Vec.fill(wordsPerBeat)(Vec.fill(inWordBytes)(Bits(8 bits)))
      val outWordMasks = Vec.fill(wordsPerBeat)(Bits(inWordBytes bits))

      for (w <- 0 until wordsPerBeat) {
        val laneHitWord = Seq.tabulate(inParam.laneCount) { i =>
          meta.acceptMask(i) && (meta.wordOffs(i) === w)
        }
        outWordMasks(w) := Seq
          .tabulate(inParam.laneCount)(i => cmd.mask(i).andMask(laneHitWord(i)))
          .reduce(_ | _)

        for (b <- 0 until inWordBytes) {
          val byteHit = Vec.tabulate(inParam.laneCount)(i => laneHitWord(i) && cmd.mask(i)(b)).asBits
          outWords(w)(b) := MuxOH(OHMasking.last(byteHit), laneByteData.map(_(b)))
        }
      }

      val bmbCmd = this(outCmd)
      when(cmd.isWrite) { bmbCmd.setWrite() } otherwise { bmbCmd.setRead() }
      bmbCmd.fragment.assignSome(
        address = meta.lineAddr @@ U(0, lineShift bits), length = U(outBeatBytes - 1),
        data = outWords.asBits, mask = outWordMasks.asBits, source = slotId
      )
      bmbCmd.last := True

      when(down.isFiring) {
        tracker.entries(slotId).assign(
          laneMask = meta.acceptMask, wordOff = meta.wordOffs, origSource = cmd.source, origContext = cmd.context
        )
      }
    }

    cmdOutNode.driveTo(io.output.cmd) { (dst, node) =>
      dst := node(outCmd)
    }

    build()
  }

  private val rspArea = new CtrlArea {
    val rsp = get(io.output.rsp)
    val entry = tracker.entries(rsp.source)
    val words = rsp.data.subdivideIn(inParam.dataWidth bits)

    put(io.input.rsp, synchronous = true) { dst =>
      dst.assignSome(source = entry.origSource, context = entry.origContext, laneMask = entry.laneMask)
      for (i <- 0 until inParam.laneCount) {
        dst.data(i) := words(entry.wordOff(i))
      }
    }

    when(isFiring) {
      assert(rsp.isSuccess, "SimdBusCoalescer received BMB error response")
      tracker.slotPool.free(rsp.source)
    }
  }
}
