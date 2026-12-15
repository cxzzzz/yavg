package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{OHMasking, OHToUInt, master}
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusConfig}

case class SimpleLoadStoreMemTag(rspBufSize: Int) extends Bundle {
  val slotId = UInt(log2Up(rspBufSize) bits)
}

class SimpleLoadStorePlugin(cp: YavgCoreParam, rspBufSize: Int)
    extends ExecutePlugin
    with LoadStoreService {
  def this(cp: YavgCoreParam) = this(cp, cp.warpNum max 2)

  require(
    rspBufSize >= 2,
    s"SimpleLoadStorePlugin rspBufSize must be at least 2, got $rspBufSize"
  )

  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq[Node]()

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

  private def memTagGen = SimpleLoadStoreMemTag(rspBufSize)

  lazy val memIf = host.rework {
    Vec.fill(cp.threadNumPerWarp) {
      master(
        CoreMemBus(
          CoreMemBusConfig(
            dataWidth = cp.xlen,
            addrWidth = cp.addrWidth,
            flagsGen = new DataMemFlags(),
            tagGen = Bits(memTagGen.getBitsWidth bits)
          )
        )
      )
    }
  }

  val logic = during build new Area {

    val inNode, reqNode, reorderInNode, reorderOutNode, rspNode, joinNode,
        outNode = Node()
    val allocCtrl, preFenceRwCtrl = CtrlLink()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(rspBufSize) bits)
    val reqForkNodes = Seq.fill(cp.threadNumPerWarp) { Node() }

    inNode >> allocCtrl >> ForkL(true) >> Seq(reorderInNode, reqNode)

    reqNode >> ForkL(true) >> reqForkNodes
    reorderInNode >> ReorderL(rspBufSize)(
      reorderInAddr,
      reorderOutAddr
    ) >> reorderOutNode
    Seq(reorderOutNode, rspNode) >> JoinL() >> joinNode
    joinNode >-> outNode >> ForkL(false) >> Seq(pre.wbNode, preFenceRwCtrl)
    preFenceRwCtrl >> pre.fenceRwNode

    val slotId = Payload(UInt(log2Up(rspBufSize) bits))
    val slotUsed = Reg(Bits(rspBufSize bits)) init 0
    val lsuInflightCnt = Vec.fill(cp.warpNum) {
      Reg(UInt(log2Up(rspBufSize + 1) bits)) init 0
    }

    val rspDataBuf = Vec.fill(rspBufSize) {
      Vec.fill(cp.threadNumPerWarp) { Reg(Bits(cp.xlen bits)) }
    }
    val rspDataBufValid = Vec.fill(rspBufSize) {
      Vec.fill(cp.threadNumPerWarp) { Reg(Bool()) init False }
    }
    val rspDataBufMergedValid = Vec.fill(rspBufSize) { Bool() }
    for (slot <- 0 until rspBufSize) {
      rspDataBufMergedValid(slot) := rspDataBufValid(slot).reduce(_ && _)
    }

    val immExt = Payload(SInt(cp.xlen bits))
    val addrOffset = Payload(UInt(log2Up(cp.xlen / 8) bits))
    val addr = Payload(UInt(cp.xlen bits))
    val in_ = new inNode.Area {
      immExt := this(IMM_I.value).asSInt.resize(cp.xlen)

      for (i <- 0 until cp.threadNumPerWarp) {
        this(addr, i) := (this(
          RS1.value,
          i
        ).asUInt.intoSInt + immExt).asUInt.resized
        this(addrOffset, i) := this(addr, i)(0 until log2Up(cp.xlen / 8))
        when(this.isFiring && cp.threadMask(i) && pre.op =/= OPType.FENCE) {
          assert(this(addrOffset, i) % pre.dataSize === 0)
        }
      }
    }

    val alloc = new allocCtrl.Area {
      val freeSlotMask = ~slotUsed
      val allocSlotId = OHToUInt(OHMasking.first(freeSlotMask))
      val slotFull = slotUsed.andR
      val fenceWait =
        (this(pre.op) === OPType.FENCE) && (lsuInflightCnt(this(cp.warpId)) =/= 0)
      haltWhen(slotFull || fenceWait)

      this(slotId) := allocSlotId
      when(down.isFiring) {
        assert(
          !slotUsed(allocSlotId),
          "SimpleLoadStorePlugin allocated already-used slot"
        )
        slotUsed(allocSlotId) := True
      }
    }

    for (i <- 0 until cp.threadNumPerWarp) {
      val reqForkNode = reqForkNodes(i)
      val memReq = memIf(i).req
      val reqFork = new reqForkNode.Area {

        this.ready := False
        memReq.setIdle()

        val memByte = memReq.data.getBitsWidth / 8
        val strbPre = ((U(1, memByte bits) |<< pre.dataSize) - 1).asBits
        // val addrOffsetMask = (pre.dataSize - 1).resize(log2Up(cp.xlen/8))

        when(cp.threadMask(i)) {
          val reqTag = memTagGen
          this.driveTo(memReq)((req, node) => {
            reqTag.slotId := this(slotId)
            req.tag := reqTag.asBits
            when(pre.op === OPType.FENCE) {
              req.address := 0
              req.data := 0
              req.mask := 0
              req.flags.fence := True
              req.write := False
            } otherwise {
              req.address := ((this(addr, i) >> log2Up(memByte)) << log2Up(
                memByte
              )).resized
              req.data := this(RS2.value, i) |<< (this(addrOffset, i) * 8)
              req.flags.fence := False
              req.mask := strbPre |<< this(addrOffset, i)
              req.write := pre.op === OPType.ST
            }
          })

          when(memReq.fire && memReq.write) {
            assert(rspDataBufValid(this(slotId))(i) === False)
            rspDataBufValid(this(slotId))(i) := True
          }
        } otherwise {
          this.ready := True
          when(this.isFiring) {
            assert(rspDataBufValid(this(slotId))(i) === False)
            rspDataBufValid(this(slotId))(i) := True
          }
        }
      }
    }

    for (i <- 0 until cp.threadNumPerWarp) {
      val memRsp = memIf(i).rsp
      val memTag = memTagGen
      memTag.assignFromBits(memRsp.tag)

      memRsp.ready := rspDataBufValid(memTag.slotId)(i) === False
      when(memRsp.fire) {
        assert(
          slotUsed(memTag.slotId),
          "SimpleLoadStorePlugin received response for unused slot"
        )
        rspDataBufValid(memTag.slotId)(i) := True
        rspDataBuf(memTag.slotId)(i) := memRsp.data
      }
    }

    reorderInAddr := reorderInNode(slotId)
    val rspDataBufFirstValidIdx =
      OHToUInt(OHMasking.first(rspDataBufMergedValid))
    reorderOutAddr := rspDataBufFirstValidIdx

    rspNode.valid := rspDataBufMergedValid.asBits.orR
    when(rspNode.isFiring) {
      assert(
        slotUsed(rspDataBufFirstValidIdx),
        "SimpleLoadStorePlugin freeing unused slot"
      )
      slotUsed(rspDataBufFirstValidIdx) := False
      rspDataBufValid(rspDataBufFirstValidIdx).foreach(_ := False)
    }

    for (w <- 0 until cp.warpNum) {
      val inc =
        allocCtrl.down.isFiring && (allocCtrl.down(pre.op) =/= OPType.FENCE) && (allocCtrl.down(cp.warpId) === w)
      val dec =
        joinNode.isFiring && (joinNode(pre.op) =/= OPType.FENCE) && (joinNode(cp.warpId) === w)
      when(inc) {
        assert(
          lsuInflightCnt(w) < rspBufSize,
          s"SimpleLoadStorePlugin inflight count overflow on warp $w"
        )
      }
      when(dec) {
        assert(
          lsuInflightCnt(w) > 0,
          s"SimpleLoadStorePlugin inflight count underflow on warp $w"
        )
      }
      lsuInflightCnt(w) := lsuInflightCnt(w) + inc.asUInt - dec.asUInt
    }

    val rspData = Payload(Bits(cp.xlen bits))
    val rsp = new rspNode.Area {
      for (i <- 0 until cp.threadNumPerWarp) {
        this(rspData, i) := rspDataBuf(rspDataBufFirstValidIdx)(i)
        // this(RD.value, i) := rspDataBuf(rspDataBufFirstValidIdx)(i)
      }
    }

    val join = new joinNode.Area {
      this(RD.strb).setAll()
      for (i <- 0 until cp.threadNumPerWarp) {
        val shiftedRsp = this(rspData, i) >> (this(addrOffset, i) * 8)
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

    val preFenceRw = new preFenceRwCtrl.Area {
      pre.fenceRwNode.updatePC.setIdle()
      terminateWhen(pre.op =/= OPType.FENCE)
    }
  }
}
