package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, CtrlLink, ForkLink, JoinLink, Link, Node, Payload, StageLink}
import yavg.lib.plugin._
import yavg.GlobalParam
import yavg.rtl.lib.pipeline.ReorderLink
import yavg.rtl.lib.FiberPlugin
import spinal.core.HardMap
import yavg.rtl.misc.{PipelineComponent, PipelineService}

import scala.collection.immutable.Seq

case class FetchParam(
                      tagWidth:Int,
                     )

class FetchPlugin(gp:GlobalParam) extends FiberPlugin with FetchService with PipelineService {

  case class ICacheTag() extends Bundle {
    val wid = UInt(log2Up(gp.warpNum) bits)
    val uuid = UInt(gp.uuidWidth bits)
  }

  override def headNodes(): Seq[Node] = Seq(logic.inNode)
  override def tailNodes(): Seq[Node] = Seq(logic.outNode)

  override def getICacheIf: MemBusIf = logic.iCacheIf

  val logic = during build new Area{


    import gp._

    val iCacheIf = master(MemBusIf(dataWidth=gp.instrWidth, addrWidth=gp.iCacheAddWidth,
      flagsWidth = 3, tagWidth = ICacheTag().getBitsWidth))

    val iCacheReqNode,iCacheRspNode = Node()
    val inNode, reorderInNode, reorderOutNode, joinNode ,outNode = Node()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(warpNum) bits)

    inNode >>FK(true)>> Seq(reorderInNode, iCacheReqNode)
    reorderInNode >>R(warpNum)(reorderInAddr, reorderOutAddr)>> reorderOutNode
    Seq(reorderOutNode, iCacheRspNode) >>J()>> joinNode
    joinNode >-> outNode

    iCacheIf.req << iCacheReqNode.toStream((node) => {
      val reqPayload = cloneOf(iCacheIf.req.payload)
      reqPayload.write := False
      reqPayload.flags := 0
      reqPayload.strb.setAll()
      reqPayload.data := 0
      reqPayload.addr := node(pc)

      reqPayload.tag := {
        val tag = new ICacheTag()
        tag.uuid := node(uuid)
        tag.wid := node(warpId)
        tag.asBits
      }

      when(iCacheIf.req.fire){
        assert(node(pc) % 4 === 0, "PC must be aligned to 4 bytes")
      }
      reqPayload
    })

    reorderInAddr := reorderInNode(warpId)

    iCacheRspNode.driveFrom(iCacheIf.rsp)((node, rsp)=>{
      val rspTag = rsp.tag.as(ICacheTag())
      node(instr) := rsp.data
      reorderOutAddr := rspTag.wid
    })
  }
}

