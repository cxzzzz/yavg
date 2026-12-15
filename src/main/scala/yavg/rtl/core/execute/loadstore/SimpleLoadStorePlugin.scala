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

case class SimpleLoadStoreMemTag(warpNum: Int) extends Bundle {
  val fence = Bool()
  val wid = UInt(log2Up(warpNum) bits)
}

class SimpleLoadStorePlugin(cp: YavgCoreParam)
    extends ExecutePlugin
    with LoadStoreService {
  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum {
    val LD, ST, FENCE = newElement()
  }

  val pre = during setup new Area {

    assert(cp.dCacheDataWidth == cp.xlen) // TODO: support different data width
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode, fenceRwNode = host[ScheduleService].addResumeWarpNode()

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

  lazy val memIf = host.rework {
    Vec.fill(cp.threadNumPerWarp) {
      master(
        CoreMemBus(
          CoreMemBusConfig(
            dataWidth = cp.xlen,
            addrWidth = cp.addrWidth,
            flagsGen = new DataMemFlags(),
            tagGen =
              Bits((new SimpleLoadStoreMemTag(cp.warpNum)).getBitsWidth bits)
          )
        )
      )
    }
  }

  val logic = during build new Area {

    val inNode, reqNode, reorderInNode, reorderOutNode, rspNode, joinNode,
        outNode = Node()
    val preRwCtrl, preFenceRwCtrl = CtrlLink()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(cp.warpNum) bits)
    val reqForkNodes = Seq.fill(cp.threadNumPerWarp) { Node() }

    inNode >> ForkL(true) >> Seq(reorderInNode, reqNode, preRwCtrl)
    preRwCtrl >> pre.rwNode

    reqNode >> ForkL(false) >> reqForkNodes
    reorderInNode >> ReorderL(cp.warpNum)(
      reorderInAddr,
      reorderOutAddr
    ) >> reorderOutNode
    Seq(reorderOutNode, rspNode) >> JoinL() >> joinNode
    joinNode >-> outNode >> ForkL(false) >> Seq(pre.wbNode, preFenceRwCtrl)
    preFenceRwCtrl >> pre.fenceRwNode

    val rspDataBuf = Vec.fill(cp.warpNum) {
      Vec.fill(cp.threadNumPerWarp) { Reg(Bits(cp.xlen bits)) }
    }
    val rspDataBufValid = Vec.fill(cp.warpNum) {
      Vec.fill(cp.threadNumPerWarp) { Reg(Bool()) init False }
    }
    val rspDataBufMergedValid = Vec.fill(cp.warpNum) { Bool() }
    for (wid <- 0 until cp.warpNum) {
      rspDataBufMergedValid(wid) := rspDataBufValid(wid).reduce(_ && _)
    }

    val immExt = Payload(SInt(cp.xlen bits))
    val addrOffset = Payload(UInt(log2Up(cp.xlen / 8) bits))
    val addr = Payload(UInt(cp.xlen bits))
    val memTag = new SimpleLoadStoreMemTag(cp.warpNum)
    val in_ = new inNode.Area {
      immExt := this(IMM_I.value).asSInt.resize(cp.xlen)
      memTag.wid := cp.warpId

      for (i <- 0 until cp.threadNumPerWarp) {
        this(addr, i) := (this(
          RS1.value,
          i
        ).asUInt.intoSInt + immExt).asUInt.resized
        this(addrOffset, i) := this(addr, i)(0 until log2Up(cp.xlen / 8))
        when(this.isFiring && cp.threadMask(i)) {
          assert(this(addrOffset, i) % pre.dataSize === 0)
        }
      }
    }

    val preRw = new preRwCtrl.Area {
      pre.rwNode.updatePC.setIdle()
      terminateWhen(pre.op === OPType.FENCE)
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
          val reqTag = new SimpleLoadStoreMemTag(cp.warpNum)
          this.driveTo(memReq)((req, node) => {
            when(pre.op === OPType.FENCE) {
              req.address := 0
              req.data := 0
              req.mask := 0
              req.flags.fence := True

              reqTag.fence := True
              reqTag.wid := cp.warpId
              req.tag := reqTag.asBits
              req.write := False
            } otherwise {
              req.address := ((this(addr, i) >> log2Up(memByte)) << log2Up(
                memByte
              )).resized
              req.data := this(RS2.value, i) |<< (this(addrOffset, i) * 8)
              req.flags.fence := False
              req.mask := strbPre |<< this(addrOffset, i)
              reqTag.fence := False
              reqTag.wid := cp.warpId
              req.tag := reqTag.asBits
              req.write := pre.op === OPType.ST
            }
          })

          when(memReq.fire && memReq.write) {
            assert(rspDataBufValid(cp.warpId)(i) === False)
            rspDataBufValid(cp.warpId)(i) := True
          }
        } otherwise {
          this.ready := True
          when(this.isFiring) {
            assert(rspDataBufValid(cp.warpId)(i) === False)
            rspDataBufValid(cp.warpId)(i) := True
          }
        }
      }
    }

    for (i <- 0 until cp.threadNumPerWarp) {
      val memRsp = memIf(i).rsp
      val memTag = new SimpleLoadStoreMemTag(cp.warpNum)
      memTag.assignFromBits(memRsp.tag)

      memRsp.ready := rspDataBufValid(memTag.wid)(i) === False
      when(memRsp.fire) {
        rspDataBufValid(memTag.wid)(i) := True
        rspDataBuf(memTag.wid)(i) := memRsp.data
      }
    }

    reorderInAddr := reorderInNode(cp.warpId)
    val rspDataBufFirstValidIdx =
      OHToUInt(OHMasking.first(rspDataBufMergedValid))
    reorderOutAddr := rspDataBufFirstValidIdx

    rspNode.valid := rspDataBufMergedValid.asBits.orR
    when(rspNode.isFiring) {
      rspDataBufValid(rspDataBufFirstValidIdx).foreach(_ := False)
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
