package yavg.core.issue.regfile

import spinal.core._
import spinal.lib.{Stream, StreamArbiterFactory}
import spinal.lib.misc.pipeline.{CtrlLink, DirectLink, Link, Node, Payload, StageLink}
import spinal.lib.misc.plugin.FiberPlugin
import yavg.isa.SrcOperand
import yavg.lib.pipeline.ArbiterLink
import yavg.misc.PipelineService
import yavg.lib.pipeline.TypedNode

import scala.collection.mutable

case class WriteBackPayload(addrWidth:Int, dataWidth:Int, dataParal:Int) extends Area{
  val VALUE = Payload(Vec.fill(dataParal){Bits(dataWidth bits)})
  val ADDR = Payload(UInt(addrWidth bits))
  val STRB = Payload(Bits(dataWidth/8 bits))
  val MASK = Payload(Bits(dataParal bits))
}

trait WarpRegfileService {
  def addSrcOperand(src:SrcOperand): Unit
  def addWriteBackNode(priority:Int): TypedNode[WriteBackPayload]
}

class WarpRegfilePlugin(val registerNum:Int, val dataWidth:Int, val dataParal:Int, val constValueMap:Map[Int, Seq[Int]]) extends FiberPlugin with WarpRegfileService with PipelineService {

  val srcs = mutable.LinkedHashSet[SrcOperand]()


  override def addSrcOperand(src: SrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  val wbPayload = WriteBackPayload(addrWidth = log2Up(registerNum), dataWidth = dataWidth, dataParal = dataParal)
  val wbPriorities = mutable.LinkedHashMap[Node,Int]()

  override def addWriteBackNode(priority: Int) = {
    val wbInNode = new TypedNode(wbPayload)
    wbPriorities(wbInNode) = priority
    wbInNode
  }


  override def getLinks(): Seq[Link] = Seq(logic.inPipeLink, logic.readRegLink, logic.outPipeLink, logic.wbArbiterLink)
  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = Seq(logic.outNode)

  val logic = during build new Area {
    val register = Mem.fill(registerNum){Vec.fill(dataParal){Bits(dataWidth bits)}}
    for((addr, value)<- constValueMap){
      for(i <- 0 until dataParal){
        register(addr)(i) init (value(i))
      }
    }

    val wbNode = (new Node)
    val wbArbiterLink = new ArbiterLink()(wbPriorities.toSeq.sortBy(_._2).map(_._1), wbNode)

    val wbLogic = new wbNode.Area{
      val wbByteMask = Vec[Bits](wbPayload.MASK.asBools.map(Mux[Bits](_, wbPayload.STRB, 0))).asBits
      register.write(address = wbPayload.ADDR, data = wbPayload.VALUE, mask = wbByteMask, enable = isFiring)
    }

    val inNode, readRegNode, readRegOutNode , outNode = new Node
    val inPipeLink = new DirectLink(inNode, readRegNode)
    val readRegLink = new CtrlLink(readRegNode, readRegOutNode)
    val outPipeLink = {
      new StageLink(readRegOutNode, outNode)
    }

    val readReg = new readRegNode.Area{
      for(src <- srcs) {
        for(i <- 0 until dataParal){
          this(src.value, i).assignDontCare()
          when(src.valid) {
            this(src.value, i) := register(src.addr).apply(i)
          }
        }
      }
    }
  }
}
