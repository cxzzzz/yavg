package yavg.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, CtrlLink, ForkLink, JoinLink, Link, Node, Payload, StageLink}
import spinal.lib.misc.plugin._
import yavg.GlobalParam
import yavg.lib.pipeline.ReorderLink
import yavg.misc.PipelineService
import spinal.core.HardMap
import yavg.lib.PipelineComponent

import scala.collection.immutable.Seq

case class FetchParam(
                      tagWidth:Int,
                     )

class FetchPlugin(gp:GlobalParam) extends FiberPlugin with FetchService with PipelineService {

  case class ICacheTag() extends Bundle {
    val wid = UInt(log2Up(gp.warpNum) bits)
    val uuid = UInt(gp.uuidWidth bits)
  }

  override def getLinks(): Seq[Link] = Seq(logic.inPipeLink, logic.forkLink, logic.reorderLink, logic.joinLink, logic.outPipeLink)
  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = Seq(logic.outNode)

  val logic = during build new Area{


    import gp._

    val iCacheIf = master(MemBusIf(dataWidth=gp.instWidth, addrWidth=gp.iCacheAddWidth,
      flagsWidth = 3, tagWidth = ICacheTag().getBitsWidth))

    val iCacheReqNode,iCacheRspNode = Node()
    val inNode, inPipeNode, reorderInNode, reorderOutNode, joinNode ,outNode = Node()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(warpNum) bits)

    val inPipeLink = new StageLink(inNode, inPipeNode)
    val forkLink = new ForkLink(inPipeNode, Seq(reorderInNode, iCacheReqNode), synchronous =  true)
    val reorderLink = new ReorderLink(warpNum)(reorderInNode, reorderOutNode)(reorderInAddr, reorderOutAddr)
    val joinLink = new JoinLink(Seq(reorderOutNode, iCacheRspNode), joinNode)
    val outPipeLink = new StageLink(joinNode, outNode)

    iCacheIf.req << iCacheReqNode.toStream((node) => {
      val reqPayload = cloneOf(iCacheIf.req.payload)
      reqPayload.write := False
      reqPayload.flags := 0
      reqPayload.mask.setAll()
      reqPayload.data := 0
      reqPayload.addr := node(pc) >> 2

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

