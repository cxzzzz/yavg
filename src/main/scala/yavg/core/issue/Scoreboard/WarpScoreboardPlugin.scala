package yavg.core.issue.Scoreboard

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import yavg.core.issue.regfile.WriteBackPayload
import yavg.isa.{DstOperand, SrcOperand}
import yavg.lib.pipeline.TypedNode
import yavg.misc.PipelineService

import scala.collection.mutable

trait WarpScoreboardService {
  def addSrcOperand(src: SrcOperand): Unit
  def addDstOperand(dst: DstOperand): Unit
  def addWriteBackNode(node:TypedNode[WriteBackPayload]): Unit
}

class WarpScoreboardPlugin(registerNum:Int) extends FiberPlugin with WarpScoreboardService with PipelineService {

  val srcs = mutable.LinkedHashSet[SrcOperand]()
  val dsts = mutable.LinkedHashSet[DstOperand]()

  val wbNodes = mutable.ArrayBuffer[TypedNode[WriteBackPayload]]()

  override def addSrcOperand(src: SrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  override def addDstOperand(dst: DstOperand): Unit = {
    assert(dst.addrWidth == log2Up(registerNum))
    dsts.add(dst)
  }

  override def addWriteBackNode(node: TypedNode[WriteBackPayload]): Unit = {
    assert (node.payloadArea.addrWidth == log2Up(registerNum))
    wbNodes.append(node)
  }

  override def getLinks(): Seq[Link] = Seq(logic.inPipeLink, logic.checkRawLink, logic.outPipeLink)
  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = Seq(logic.outNode)

  val logic = during build new Area{

    val inNode, checkRawNode, checkRawOutNode, outNode = new Node()
    val inPipeLink = new DirectLink(inNode, checkRawNode)
    val checkRawLink = new CtrlLink(checkRawNode, checkRawOutNode)
    val outPipeLink = new StageLink(checkRawOutNode, outNode)

    val inUse = Reg(Bits(registerNum bits)) init 0
    val checkRaw = new checkRawNode.Area{
      for(dst <- dsts){
        when(dst.valid){
          inUse(dst.addr) := True
        }
      }
      val raw = srcs.map(src => src.valid && inUse(src.addr)).reduce(_ || _)
      checkRawLink.haltWhen(raw)
    }

    for(wbNode <- wbNodes){
        when(wbNode.isFiring){
          import wbNode._
          inUse(wbNode.addr) := False
        }
    }
  }
}
