package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbSourceParameter}
import spinal.lib.misc.pipeline.{Node, Payload}
import spinal.lib.{CountOne, Flow, OHMasking, OHToUInt, Stream, master}
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.BusyContributor
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.{SlotPool, UpDownCounter}
import yavg.rtl.lib.pipeline.CtrlLink

class SimpleLoadStorePlugin(
    cp: YavgCoreParam,
    rspBufSize: Option[Int] = None,
    maxPendingPerWarp: Int = 32
) extends ExecutePlugin
    with LoadStoreService
    with BusyContributor {
  private val loadSlotCount = rspBufSize.getOrElse(cp.warpNum max 2)

  require(
    loadSlotCount >= 2,
    s"SimpleLoadStorePlugin rspBufSize must be at least 2, got $loadSlotCount"
  )
  require(
    maxPendingPerWarp >= cp.threadNumPerWarp,
    s"SimpleLoadStorePlugin maxPendingPerWarp ($maxPendingPerWarp) must be >= threadNumPerWarp (${cp.threadNumPerWarp})"
  )

  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq[Node]()
  override def isBusy: Bool = logic.isBusy

  object OPType extends SpinalEnum {
    val LD, ST, FENCE = newElement()
  }

  val pre = during setup new Area {

    assert(cp.dCacheDataWidth == cp.xlen) // TODO: support different data width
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
    // BMB context encodes Option[slotId] via Flow: valid=True for LD (slotId), valid=False for decoupled ST.
    val lsuBmbParam = BmbAccessParameter(cp.addrWidth, cp.xlen)
      .addSources(
        cp.warpNum,
        BmbSourceParameter(
          contextWidth = lsuContextType().getBitsWidth,
          lengthWidth = wordAlignShift,
          maximumPendingTransaction = maxPendingPerWarp
        )
      )
      .toBmbParameter()

    Vec.fill(cp.threadNumPerWarp) {
      master(Bmb(lsuBmbParam))
    }
  }

  val logic = during build new Area {

    val inNode, reqNode = Node()
    val fenceCtrl, issueCtrl, loadReorderInCtrl, loadReorderOutCtrl = CtrlLink()
    val loadReorderInAddr, loadReorderOutAddr = UInt(slotIdWidth bits)
    val reqForkNodes = Seq.fill(cp.threadNumPerWarp) { Node() }

    // LD and ST share a single in-order issueCtrl so same-warp memory ops cannot overtake each other
    // before entering BMB (where source=warpId preserves same-address ordering). ST bypasses ReorderL/wbNode
    // via loadReorderInCtrl (terminateWhen + ignoreReadyWhen).
    inNode >> DemuxL((inNode(pre.op) === OPType.FENCE).asUInt) >> Seq(
      issueCtrl,
      fenceCtrl
    )
    fenceCtrl >> pre.fenceRwNode

    issueCtrl >> ForkL(true) >> Seq(loadReorderInCtrl, reqNode)
    reqNode >> ForkL(true) >> reqForkNodes
    loadReorderInCtrl >> ReorderL(loadSlotCount)(
      loadReorderInAddr,
      loadReorderOutAddr
    ) >> loadReorderOutCtrl >-> pre.wbNode

    val slotId = Payload(UInt(slotIdWidth bits))
    val slotPool = SlotPool(loadSlotCount)
    val memInflightCnt = Seq.fill(cp.warpNum)(
      UpDownCounter(maxValue = maxPendingPerWarp, maxStep = cp.threadNumPerWarp)
    )
    val isBusy = Vec(memInflightCnt.map(!_.isEmpty)).asBits.orR

    val rspBuf = new Area {
      val data = Vec.fill(loadSlotCount) {
        Vec.fill(cp.threadNumPerWarp) { Reg(Bits(cp.xlen bits)) }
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
          "SimpleLoadStorePlugin received response for unused slot"
        )
        markLaneDone(slot, lane)
        data(slot)(lane) := rspData
      }

      case class PopPayload() extends Bundle {
        val slotId = UInt(slotIdWidth bits)
        val data = Vec.fill(cp.threadNumPerWarp) { Bits(cp.xlen bits) }
      }

      val pop = Stream(PopPayload())
      val firstReadySlot = OHToUInt(OHMasking.first(slotReady))
      pop.valid := slotReady.asBits.orR
      pop.payload.slotId := firstReadySlot
      pop.payload.data := data(firstReadySlot)
      when(pop.fire) {
        slotPool.free(firstReadySlot)
        laneValid(firstReadySlot).foreach(_ := False)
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
      this(slotId) := joinStream(
        slotPool.alloc,
        cond = this(pre.op) === OPType.LD,
        synchronous = true
      )
      // Conservative maxStep headroom check avoids putting CountOne(threadMask)+adder in series with BMB cmd.valid.
      haltWhen(!Vec(memInflightCnt.map(_.canIncrementMax))(this(cp.warpId)))
    }

    val loadReorderIn = new loadReorderInCtrl.Area {
      terminateWhen(this(pre.op) === OPType.ST)
      // ST does not allocate a load slot, so ignore ReorderL backpressure when rspBuf is full.
      ignoreReadyWhen(this(pre.op) === OPType.ST)
    }

    for (i <- 0 until cp.threadNumPerWarp) {
      val reqForkNode = reqForkNodes(i)
      val memCmd = memIf(i).cmd
      val reqFork = new reqForkNode.Area {
        this.ready := False
        memCmd.setIdle()

        val strbPre = ((U(1, wordBytes bits) |<< pre.dataSize) - 1).asBits
        val cmdSlot = lsuContextType()
        cmdSlot.valid := this(pre.op) === OPType.LD
        cmdSlot.payload := Mux(
          this(pre.op) === OPType.LD,
          this(slotId),
          U(0, slotIdWidth bits)
        )

        when(cp.threadMask(i)) {
          this.driveTo(memCmd) { (cmd, _) =>
            cmd.source := this(cp.warpId)
            cmd.context := cmdSlot.asBits
            when(this(pre.op) === OPType.ST) {
              cmd.setWrite()
            } otherwise {
              cmd.setRead()
            }
            cmd.address := this(wordIdx, i) @@ U(0, wordAlignShift bits)
            cmd.length := wordBytes - 1
            cmd.data := this(RS2.value, i) |<< (this(addrOffset, i) * 8)
            cmd.mask := strbPre |<< this(addrOffset, i)
            cmd.last := True
          }
        } otherwise {
          this.ready := True
          when(this.isFiring && this(pre.op) === OPType.LD) {
            rspBuf.markLaneDone(this(slotId), i)
          }
        }
      }
    }

    val rspLogics = for (i <- 0 until cp.threadNumPerWarp) yield new Area {
      // SlotPool guarantees an empty rspBuf entry for every in-flight LD, and ST only decrements memInflightCnt.
      val memRsp = memIf(i).rsp.freeRun()
      val rspSlot = memRsp.context.as(lsuContextType)

      when(memRsp.fire) {
        assert(
          memRsp.isSuccess,
          "SimpleLoadStorePlugin received BMB error response"
        )
        assert(
          memRsp.last,
          "SimpleLoadStorePlugin expects single-beat BMB responses"
        )
        when(rspSlot.valid) {
          rspBuf.writeLane(rspSlot.payload, i, memRsp.data)
        }
      }
    }

    // Compute activeLaneCount in parallel with BMB cmd.ready so CountOne stays off the cmd.fire -> counter critical path.
    val issueActiveLaneCount = CountOne(issueCtrl.down(cp.threadMask))
    for (w <- 0 until cp.warpNum) {
      val cmdCount = Mux(
        issueCtrl.down.isFiring && (issueCtrl.down(cp.warpId) === w),
        issueActiveLaneCount,
        U(0)
      )
      val rspCount = CountOne(
        Vec.tabulate(cp.threadNumPerWarp)(i =>
          memIf(i).rsp.fire && (memIf(i).rsp.source === w)
        )
      )
      memInflightCnt(w).increment(cmdCount)
      memInflightCnt(w).decrement(rspCount)
    }

    loadReorderInAddr := loadReorderInCtrl.down(slotId)
    loadReorderOutAddr := rspBuf.pop.payload.slotId
    val loadReorderOut = new loadReorderOutCtrl.Area {
      val pop = joinStream(rspBuf.pop)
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
