package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{OHMasking, OHToUInt, master}
import yavg.GlobalParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.lib.{MemBus, MemBusConfig}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.pipeline.CtrlNode

case class SimpleLoadStoreMemTag(warpNum:Int) extends Bundle{
  val fence = Bool()
  val wid = UInt(log2Up(warpNum) bits)
}

class SimpleLoadStorePlugin(gp:GlobalParam) extends ExecutePlugin with LoadStoreService[LoadStoreMemFlags] {
  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, LD, ST, FENCE = newElement()
  }

  val pre = during setup new Area{

    assert(gp.dCacheDataWidth == gp.xlen) // TODO: support different data width
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode, fenceRwNode = host[ScheduleService].addResumeWarpNode()

    val op = Payload(OPType())
    val dataSize = Payload(UInt(log2Up((gp.xlen / 8) + 1) bits))
    val signed = Payload(Bool())

    add(Yavg.LW()).decode(op -> OPType.LD, dataSize -> U(4), signed-> True)
    add(Yavg.LH()).decode(op -> OPType.LD, dataSize -> U(2), signed-> True)
    add(Yavg.LB()).decode(op -> OPType.LD, dataSize -> U(1), signed-> True)
    add(Yavg.LHU()).decode(op -> OPType.LD, dataSize -> U(2), signed-> False)
    add(Yavg.LBU()).decode(op -> OPType.LD, dataSize -> U(1), signed-> False)
    add(Yavg.SW()).decode(op -> OPType.ST, dataSize -> U(4))
    add(Yavg.SH()).decode(op -> OPType.ST, dataSize -> U(2))
    add(Yavg.SB()).decode(op -> OPType.ST, dataSize -> U(1))

    add(Yavg.FENCE()).decode(op -> OPType.FENCE, dataSize -> U(0))

    setup()
  }


  def memIf = logic.memIf

  val logic = during build new Area{
    val memIf = Vec.fill(gp.threadNumPerWarp){master(MemBus(MemBusConfig(
      dataWidth = gp.xlen,
      addrWidth = gp.addrWidth,
      flagsGen = new LoadStoreMemFlags(),
      tagGen = Bits((new SimpleLoadStoreMemTag(gp.warpNum)).getBitsWidth bits)
    )))}

    val inNode, reqNode, reorderInNode, reorderOutNode, rspNode ,joinNode, outNode, preRwNode, preFenceRwNode = CtrlNode()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(gp.warpNum) bits)
    val reqForkNodes = Seq.fill(gp.threadNumPerWarp){Node()}

    inNode >> ForkL(true) >> Seq(reorderInNode, reqNode, preRwNode)
    preRwNode >> pre.rwNode

    reqNode >> ForkL(false) >> reqForkNodes
    reorderInNode >>ReorderL(gp.warpNum)(reorderInAddr, reorderOutAddr)>> reorderOutNode
    Seq(reorderOutNode, rspNode) >>JoinL()>> joinNode
    joinNode >-> outNode >>ForkL(false)>> Seq(pre.wbNode, preFenceRwNode)
    preFenceRwNode >> pre.fenceRwNode

    val rspDataBuf = Vec.fill(gp.warpNum){Vec.fill(gp.threadNumPerWarp){Reg(Bits(gp.xlen bits))}}
    val rspDataBufValid = Vec.fill(gp.warpNum){Vec.fill(gp.threadNumPerWarp){Reg(Bool()) init False}}
    val rspDataBufMergedValid = Vec.fill(gp.warpNum){Bool()}
    for(wid <- 0 until gp.warpNum){
      rspDataBufMergedValid(wid) := rspDataBufValid(wid).reduce(_ && _)
    }

    val immExt = Payload(SInt(gp.xlen bits))
    val addrOffset = Payload(UInt(log2Up(gp.xlen/8) bits))
    val addr = Payload(UInt(gp.xlen bits))
    val memTag = new SimpleLoadStoreMemTag(gp.warpNum)
    val in_ = new inNode.Area{
      immExt := this(IMM_I.value).asSInt.resize(gp.xlen)
      memTag.wid := gp.warpId

      for(i <- 0 until gp.threadNumPerWarp) {
        this(addr, i) := (this(RS1.value, i).asUInt.intoSInt + immExt).asUInt.resized
        this(addrOffset, i) := this(addr,i)(0 until log2Up(gp.xlen/8))
        when(this.isFiring && gp.threadMask(i)){
          assert(this(addrOffset, i) % pre.dataSize === 0)
        }
      }
    }

    val preRw = new preRwNode.Area{
      pre.rwNode.updatePC.setIdle()
      terminateWhen(pre.op === OPType.FENCE)
    }

    for(i <- 0 until gp.threadNumPerWarp){
      val reqForkNode = reqForkNodes(i)
      val memReq = memIf(i).req
      val reqFork = new reqForkNode.Area{

        this.ready := False
        memReq.setIdle()

        val memByte = memReq.data.getBitsWidth / 8
        val strbPre = ((U(1, memByte bits) |<< pre.dataSize) - 1).asBits
        //val addrOffsetMask = (pre.dataSize - 1).resize(log2Up(gp.xlen/8))

        when(gp.threadMask(i)){
          val reqTag = new SimpleLoadStoreMemTag(gp.warpNum)
          this.driveTo(memReq)((req, node)=> {
            when(pre.op === OPType.FENCE){
              req.addr := 0
              req.data := 0
              req.strb := 0
              req.flags.fence := True

              reqTag.fence := True
              reqTag.wid := gp.warpId
              req.tag := reqTag.asBits
              req.write := False
            } otherwise {
              req.addr := ((this (addr, i) >> log2Up(memByte)) << log2Up(memByte)).resized
              req.data := this (RS2.value, i) |<< (this (addrOffset, i) * 8)
              req.flags.fence := False
              req.strb := strbPre |<< this (addrOffset, i)
              reqTag.fence := False
              reqTag.wid := gp.warpId
              req.tag := reqTag.asBits
              req.write := pre.op === OPType.ST
            }
          })

          when(memReq.fire && memReq.write){
            assert(rspDataBufValid(gp.warpId)(i) === False)
            rspDataBufValid(gp.warpId)(i) := True
          }
        } otherwise {
          this.ready := True
          when(this.isFiring){
            assert(rspDataBufValid(gp.warpId)(i) === False)
            rspDataBufValid(gp.warpId)(i) := True
          }
        }
      }
    }

    for(i <- 0 until gp.threadNumPerWarp){
      val memRsp = memIf(i).rsp
      val memTag = new SimpleLoadStoreMemTag(gp.warpNum)
      memTag.assignFromBits(memRsp.tag)

      memRsp.ready := rspDataBufValid(memTag.wid)(i) === False
      when(memRsp.fire){
        rspDataBufValid(memTag.wid)(i) := True
        rspDataBuf(memTag.wid)(i) := memRsp.data
      }
    }

    reorderInAddr :=  reorderInNode(gp.warpId)
    val rspDataBufFirstValidIdx = OHToUInt(OHMasking.first(rspDataBufMergedValid))
    reorderOutAddr := rspDataBufFirstValidIdx

    rspNode.valid := rspDataBufMergedValid.asBits.orR
    when(rspNode.isFiring){
      rspDataBufValid(rspDataBufFirstValidIdx).foreach(_ := False)
    }

    val rspData = Payload(Bits(gp.xlen bits))
    val rsp = new rspNode.Area{
      for(i <- 0 until gp.threadNumPerWarp){
        this(rspData, i) := rspDataBuf(rspDataBufFirstValidIdx)(i)
        //this(RD.value, i) := rspDataBuf(rspDataBufFirstValidIdx)(i)
      }
    }

    val join = new joinNode.Area{
      this(RD.strb).setAll()
      for(i <- 0 until gp.threadNumPerWarp) {
        val shiftedRsp = this(rspData, i) >> (this (addrOffset, i) * 8)
        switch[UInt](pre.dataSize) {
          for (size <- Seq(1, 2, 4)) {
            is(size) {
              val value = shiftedRsp(0, size * 8 bits)
              val extValue = Mux[Bits](pre.signed, value.asSInt.resize(gp.xlen).asBits, value.resize(gp.xlen).asBits)
              this (RD.value, i) := extValue
            }
            default {
              this (RD.value, i).assignDontCare()
            }
          }
        }
      }
    }

    val preFenceRw = new preFenceRwNode.Area{
      pre.fenceRwNode.updatePC.setIdle()
      terminateWhen(pre.op =/= OPType.FENCE)
    }
  }
}
