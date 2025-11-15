package yavg.rtl.core.issue.Scoreboard

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.rtl.lib.FiberPlugin
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.lib.pipeline.{NodeExt, TypedNode}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.misc.PipelineService

import scala.collection.mutable

trait WarpScoreboardService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addDstOperand(dst: RegDstOperand): Unit
  def addWriteBackNode(node:TypedNode[WriteBackPayload]): Unit
}

class WarpScoreboardPlugin(registerNum:Int) extends FiberPlugin with WarpScoreboardService with PipelineService {

  val srcs = mutable.LinkedHashSet[RegSrcOperand]()
  val dsts = mutable.LinkedHashSet[RegDstOperand]()

  val wbNodes = mutable.ArrayBuffer[TypedNode[WriteBackPayload]]()

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    assert(dst.addrWidth == log2Up(registerNum))
    dsts.add(dst)
  }

  override def addWriteBackNode(node: TypedNode[WriteBackPayload]): Unit = {
    assert (node.payloads.addrWidth == log2Up(registerNum))
    wbNodes.append(node)
  }

  override def headNodes(): Seq[Node] = Seq(logic.inNode)
  override def tailNodes(): Seq[Node] = Seq(logic.outNode)

  //TODO: fix war
  val logic = during build new Area{

    val inNode, checkRawNode, checkRawOutNode, outNode = new Node()
    inNode >> checkRawNode >>C()>> checkRawOutNode >-> outNode

    val inUse = Reg(Bits(registerNum bits)) init 0
    val checkRaw = new checkRawNode.Area{
      when(this.isFiring) {
        for (dst <- dsts) {
          when(dst.valid) {
            inUse(dst.addr) := True
          }
        }
      }
      val raw = srcs.map(src => src.valid && inUse(src.addr)).reduce(_ || _)
      checkRawNode.down.asInstanceOf[CtrlLink].haltWhen(raw)
    }

    for(wbNode <- wbNodes){
        when(wbNode.isFiring){
          import wbNode._
          inUse(wbNode.addr) := False
        }
    }
  }
}
