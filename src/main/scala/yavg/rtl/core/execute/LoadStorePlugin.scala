package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{Flow, OHMasking, OHMux, OHToUInt, master}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.fetch.MemBusIf
import yavg.rtl.core.issue.IssueService
import yavg.rtl.core.schedule.ScheduleService

import scala.collection.mutable.ArrayBuffer

class LoadStorePlugin (gp:GlobalParam) extends ExecutePlugin {
  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  case class MemTag() extends Bundle {
    val wid = UInt(log2Up(gp.warpNum) bits)
    val uuid = UInt(gp.uuidWidth bits)
  }

  object OPType extends SpinalEnum{
    val NONE, LW, SW = newElement()
  }
  assert(gp.dCacheDataWidth == gp.xlen) // TODO: support different data width

  val pre = during setup new Area{
    val wbNode = host[IssueService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    val op = Payload(OPType())
    val isStore = Payload(Bool())

    add(Vortex.LW()).decode(isStore -> False).decode(op -> OPType.LW)
    add(Vortex.SW()).decode(isStore -> True).decode(op -> OPType.SW)

    rwNode(rwNode.updatePC).setIdle()
    setup()
  }

  val logic = during build new Area{
    val memIf = Vec.fill(gp.threadNumPerWarp){master(MemBusIf(dataWidth = gp.xlen , addrWidth = gp.dCacheAddrWidth,
      flagsWidth = 3, tagWidth = MemTag().getBitsWidth)) }

    val inNode, reqNode, reorderInNode, reorderOutNode, rspNode ,joinNode, outNode = Node()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(gp.warpNum) bits)
    val reqForkNodes = Seq.fill(gp.threadNumPerWarp){Node()}

    inNode >> FK(true) >> Seq(reorderInNode, reqNode)
    reqNode >> FK(false) >> reqForkNodes
    reorderInNode >>R(gp.warpNum)(reorderInAddr, reorderOutAddr)>> reorderOutNode
    Seq(reorderOutNode, rspNode) >>J()>> joinNode
    joinNode >-> outNode >>FK(false)>> Seq(pre.wbNode, pre.rwNode)

    val rspDataBuf = Vec.fill(gp.warpNum){Vec.fill(gp.threadNumPerWarp){Reg(Bits(gp.xlen bits))}}
    val rspDataBufValid = Vec.fill(gp.warpNum){Vec.fill(gp.threadNumPerWarp){Reg(Bool()) init False}}
    val rspDataBufMergedValid = Vec.fill(gp.warpNum){Bool()}
    for(wid <- 0 until gp.warpNum){
      rspDataBufMergedValid(wid) := rspDataBufValid(wid).reduce(_ && _)
    }

    val immExt = Payload(SInt(gp.xlen bits))
    val memTag = MemTag()
    val req = new reqNode.Area{
      immExt := this(IMM_I.value).asSInt.resize(gp.xlen)
      memTag.uuid := 0
      memTag.wid := gp.warpId
    }

    for(i <- 0 until gp.threadNumPerWarp){
      val reqForkNode = reqForkNodes(i)
      val memReq = memIf(i).req
      val reqFork = new reqForkNode.Area{

        this.ready := False
        memReq.setIdle()

        when(gp.threadMask(i)){
          this.driveTo(memReq)((req, node)=> {
            req.addr := (this(RS1.value, i).asSInt + immExt).asUInt
            req.data := this(RS2.value, i)
            req.flags := 0
            req.tag := memTag.asBits
            req.write := pre.isStore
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
      val memTag = memRsp.tag.as(MemTag())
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
    val rsp = new rspNode.Area{
      this(RD.strb).setAll()
      for(i <- 0 until gp.threadNumPerWarp){
        this(RD.value, i) := rspDataBuf(rspDataBufFirstValidIdx)(i)
      }
    }
  }
}
