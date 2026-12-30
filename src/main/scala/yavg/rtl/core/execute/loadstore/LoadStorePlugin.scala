package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.BusyContributor
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.{SlotPool, UpDownCounter}
import yavg.rtl.lib.bus.simd.{SimdBus, SimdBusCmd, SimdBusParameter}
import yavg.rtl.lib.pipeline.CtrlLink

class LoadStorePlugin(
    cp: YavgCoreParam,
    rspBufSize: Option[Int] = None,
    maxInflightPerWarp: Int = 8
) extends ExecutePlugin
    with LoadStoreService
    with BusyContributor {
  private val loadSlotCount = rspBufSize.getOrElse((cp.warpNum * 2) max 2)

  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq[Node]()
  override def isBusy: Bool = logic.isBusy

  object OPType extends SpinalEnum {
    val LD, ST, FENCE = newElement()
  }

  val pre = during setup new Area {
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val fenceRwNode = host[ScheduleService].addResumeWarpNode()

    val op = Payload(OPType())
    val dataSize = Payload(UInt(log2Up((cp.xlen / 8) + 1) bits))
    val signed = Payload(Bool())

    decodeDefault(ScheduleService.earlyResume -> True)

    add(Yavg.LW()).decode(op -> OPType.LD, dataSize -> U(4), signed -> True)
    add(Yavg.LH()).decode(op -> OPType.LD, dataSize -> U(2), signed -> True)
    add(Yavg.LB()).decode(op -> OPType.LD, dataSize -> U(1), signed -> True)
    add(Yavg.LHU()).decode(op -> OPType.LD, dataSize -> U(2), signed -> False)
    add(Yavg.LBU()).decode(op -> OPType.LD, dataSize -> U(1), signed -> False)
    add(Yavg.SW()).decode(op -> OPType.ST, dataSize -> U(4))
    add(Yavg.SH()).decode(op -> OPType.ST, dataSize -> U(2))
    add(Yavg.SB()).decode(op -> OPType.ST, dataSize -> U(1))

    add(Yavg.FENCE()).decode(
      op -> OPType.FENCE,
      dataSize -> U(0),
      ScheduleService.earlyResume -> False
    )

    setup()
  }

  private val wordBytes = cp.xlen / 8
  private val wordAlignShift = log2Up(wordBytes)
  private val slotIdWidth = log2Up(loadSlotCount)
  private val lsuContextType = HardType(Flow(UInt(slotIdWidth bits)))

  lazy val memIf = host.rework {
    // Context encodes Option[slotId] via Flow: valid=True for LD (slotId), valid=False for decoupled ST.
    val simdBusParam = SimdBusParameter(
      addressWidth = cp.addrWidth,
      dataWidth = cp.xlen,
      laneCount = cp.threadNumPerWarp,
      sourceWidth = log2Up(cp.warpNum),
      contextWidth = lsuContextType().getBitsWidth
    )
    master(SimdBus(simdBusParam))
  }

  val logic = during build new Area {

    val inNode, fenceOutNode, issuePipeNode, reqNode = Node()
    val fenceCtrl, issueCtrl, loadReorderInCtrl, loadReorderOutCtrl = CtrlLink()
    val loadReorderInAddr, loadReorderOutAddr = UInt(slotIdWidth bits)

    // LD and ST share a single in-order issueCtrl so same-warp memory ops cannot overtake each other
    // before entering SimdBus (where source=warpId preserves same-space ordering). ST bypasses ReorderL/wbNode
    // via loadReorderInCtrl (terminateWhen + ignoreReadyWhen).
    inNode >> DemuxL((inNode(pre.op) === OPType.FENCE).asUInt) >> Seq(
      issueCtrl,
      fenceCtrl
    )
    fenceCtrl >-> fenceOutNode >> pre.fenceRwNode

    issueCtrl >-> issuePipeNode >> ForkL(true) >> Seq(loadReorderInCtrl, reqNode)
    loadReorderInCtrl >> ReorderL(loadSlotCount)(
      loadReorderInAddr,
      loadReorderOutAddr
    ) >> loadReorderOutCtrl >-> pre.wbNode

    val slotId = Payload(UInt(slotIdWidth bits))
    val slotPool = SlotPool(loadSlotCount)
    val memInflightCnt = Seq.fill(cp.warpNum)(
      UpDownCounter(
        maxValue = maxInflightPerWarp * cp.threadNumPerWarp,
        maxStep = cp.threadNumPerWarp
      )
    )
    val isBusy = Vec(memInflightCnt.map(!_.isEmpty)).asBits.orR

    val rspBuf = new Area {
      val data = Seq.fill(cp.threadNumPerWarp) {
        Mem(Bits(cp.xlen bits), loadSlotCount)
          .addAttribute("syn_ramstyle", "block_ram")
      }
      val laneValid = Vec.fill(loadSlotCount) {
        Vec.fill(cp.threadNumPerWarp) { Reg(Bool()) init False }
      }
      val slotReady = Vec(laneValid.map(_.reduce(_ && _)))

      def markLaneDone(slot: UInt, lane: Int): Unit = {
        assert(!laneValid(slot)(lane))
        laneValid(slot)(lane) := True
      }

      def writeLane(slot: UInt, lane: Int, rspData: Bits): Unit = {
        assert(
          slotPool.isUsed(slot),
          "LoadStorePlugin received response for unused slot"
        )
        markLaneDone(slot, lane)
        data(lane).write(slot, rspData)
      }

      case class PopPayload() extends Bundle {
        val slotId = UInt(slotIdWidth bits)
        val data = Vec.fill(cp.threadNumPerWarp) { Bits(cp.xlen bits) }
      }

      // Pipeline ready-slot pop via m2sPipe while keeping laneValid set until pop.fire
      // so laneValid and slotPool.free share a single cleanup point (matching MshrRefillEngine.replayOut).
      val rawPop = Stream(UInt(slotIdWidth bits))
      val popSlot = rawPop.m2sPipe()
      val selectable = slotReady.asBits & ~UIntToOh(popSlot.payload, loadSlotCount).andMask(popSlot.valid)
      val firstReadySlot = OHToUInt(OHMasking.first(selectable))
      rawPop.valid := selectable.orR
      rawPop.payload := firstReadySlot

      // Synchronous Mem read enabled by rawPop.fire stays frozen in lockstep with popSlot.
      val popData = Vec.tabulate(cp.threadNumPerWarp) { lane =>
        data(lane).readSync(firstReadySlot, enable = rawPop.fire)
      }
      val pop = popSlot.translateWith {
        val p = PopPayload()
        p.slotId := popSlot.payload
        p.data := popData
        p
      }

      when(pop.fire) {
        laneValid(pop.payload.slotId).foreach(_ := False)
        slotPool.free(pop.payload.slotId)
      }
    }

    val immExt = Payload(SInt(cp.xlen bits))
    val wordIdx = Payload(UInt(cp.addrWidth - wordAlignShift bits))
    val addrOffset = Payload(UInt(wordAlignShift bits))
    val in_ = new inNode.Area {
      immExt := this(IMM_I.value).asSInt.resize(cp.xlen)

      for (i <- 0 until cp.threadNumPerWarp) {
        val fullAddr = (this(RS1.value, i).asUInt.intoSInt + immExt).asUInt
          .resize(cp.addrWidth)
        (this(wordIdx, i), this(addrOffset, i)) := fullAddr
        when(this.isFiring && cp.threadMask(i) && pre.op =/= OPType.FENCE) {
          assert(this(addrOffset, i) % pre.dataSize === 0)
        }
      }
    }

    val fence = new fenceCtrl.Area {
      haltWhen(!Vec(memInflightCnt.map(_.isEmpty))(this(cp.warpId)))
      pre.fenceRwNode.updatePC.setIdle()
    }

    val issue = new issueCtrl.Area {
      this(slotId) := get(
        slotPool.alloc,
        cond = this(pre.op) === OPType.LD,
        synchronous = true
      )
      // Conservative maxStep headroom check avoids putting CountOne(threadMask)+adder in series with cmd.valid.
      haltWhen(!Vec(memInflightCnt.map(_.canIncrementMax))(this(cp.warpId)))
    }

    val loadReorderIn = new loadReorderInCtrl.Area {
      terminateWhen(this(pre.op) === OPType.ST)
      // ST does not allocate a load slot, so ignore ReorderL backpressure when rspBuf is full.
      ignoreReadyWhen(this(pre.op) === OPType.ST)
    }

    val req = new reqNode.Area {
      val isLoad = this(pre.op) === OPType.LD
      val reqStream = Stream(SimdBusCmd(memIf.p))
      reqStream.setIdle()

      val strbPre = ((U(1, wordBytes bits) |<< pre.dataSize) - 1).asBits
      val cmdSlot = lsuContextType()
      cmdSlot.valid := isLoad
      cmdSlot.payload := Mux(isLoad, this(slotId), U(0))

      when(this(cp.threadMask).orR) {
        this.driveTo(reqStream) { (cmd, _) =>
          cmd.source := this(cp.warpId)
          cmd.context := cmdSlot.asBits
          cmd.isWrite := !isLoad
          cmd.laneMask := this(cp.threadMask)
          for (i <- 0 until cp.threadNumPerWarp) {
            cmd.address(i) := this(wordIdx, i) @@ U(0, wordAlignShift bits)
            cmd.data(i) := this(RS2.value, i) |<< (this(addrOffset, i) * 8)
            cmd.mask(i) := strbPre |<< this(addrOffset, i)
          }
        }
      } otherwise {
        this.ready := True
      }

      // Full decouple isolates both forward address decode and backward socket ready from Dispatch/Regfile.
      memIf.cmd << reqStream.decouple()

      when(this.isFiring && isLoad) {
        for (i <- 0 until cp.threadNumPerWarp) {
          when(!this(cp.threadMask)(i)) {
            rspBuf.markLaneDone(this(slotId), i)
          }
        }
      }
    }

    val rspLogic = new Area {
      // SlotPool guarantees an empty rspBuf entry for every in-flight LD; ST only decrements memInflightCnt.
      val memRsp = memIf.rsp.freeRun()
      val rspSlot = memRsp.context.as(lsuContextType)

      when(memRsp.fire && rspSlot.valid) {
        for (i <- 0 until cp.threadNumPerWarp) {
          when(memRsp.laneMask(i)) {
            rspBuf.writeLane(rspSlot.payload, i, memRsp.data(i))
          }
        }
      }
    }

    // Track per-warp inflight active lanes so partial-lane SimdBus responses decrement accurately.
    val issueActiveLaneCount = CountOne(issueCtrl.down(cp.threadMask))
    val rspActiveLaneCount = CountOne(memIf.rsp.laneMask)
    for (w <- 0 until cp.warpNum) {
      val cmdCount = Mux(
        issueCtrl.down.isFiring && (issueCtrl.down(cp.warpId) === w),
        issueActiveLaneCount,
        U(0)
      )
      val rspCount = Mux(
        memIf.rsp.fire && (memIf.rsp.source === w),
        rspActiveLaneCount,
        U(0)
      )
      memInflightCnt(w).increment(cmdCount)
      memInflightCnt(w).decrement(rspCount)
    }

    loadReorderInAddr := loadReorderInCtrl.down(slotId)
    loadReorderOutAddr := rspBuf.pop.payload.slotId
    val loadReorderOut = new loadReorderOutCtrl.Area {
      val pop = get(rspBuf.pop)
      this(RD.strb).setAll()
      for (i <- 0 until cp.threadNumPerWarp) {
        val shiftedRsp = pop.data(i) >> (this(addrOffset, i) * 8)
        switch[UInt](pre.dataSize) {
          for (size <- Seq(1, 2, 4)) {
            is(size) {
              val value = shiftedRsp(0, size * 8 bits)
              val extValue = Mux[Bits](
                pre.signed,
                value.asSInt.resize(cp.xlen).asBits,
                value.resize(cp.xlen).asBits
              )
              this(RD.value, i) := extValue
            }
            default {
              this(RD.value, i).assignDontCare()
            }
          }
        }
      }
    }
  }
}
