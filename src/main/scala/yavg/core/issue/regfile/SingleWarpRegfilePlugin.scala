package yavg.core.issue.regfile

import spinal.core._
import spinal.lib.{Stream, StreamArbiterFactory}
import spinal.lib.misc.pipeline.{CtrlLink, DirectLink, Link, Node, StageLink}
import spinal.lib.misc.plugin.FiberPlugin
import yavg.isa.SrcOperand
import yavg.misc.PipelineService

import scala.collection.mutable

trait SingleWarpRegfileService {
  def addSrcOperand(src:SrcOperand): Unit
  def addWriteBackIf(priority:Int):SingleWarpWriteBackIf
}

case class SingleWarpWriteBackIfPayload(addrWidth:Int, dataWidth:Int, dataParal:Int) extends Bundle{
  val addr = UInt(addrWidth bits)
  val mask = Bits(dataParal bits)
  val strb = Bits(dataWidth/8 bits)
  val value = Vec.fill(dataParal){Bits(dataWidth bits)}
}
case class SingleWarpWriteBackIf(addrWidth:Int, dataWidth:Int, dataParal:Int) extends Stream(SingleWarpWriteBackIfPayload(addrWidth, dataWidth, dataParal))

class SingleWarpRegfilePlugin(val registerNum:Int, val dataWidth:Int,  val dataParal:Int, val constValueMap:Map[Int, Seq[Int]]) extends FiberPlugin with SingleWarpRegfileService with PipelineService {

  val srcs = mutable.LinkedHashSet[SrcOperand]()
  val wbPriorities = mutable.LinkedHashMap[SingleWarpWriteBackIf,Int]()

  override def addSrcOperand(src: SrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  override def addWriteBackIf(priority: Int): SingleWarpWriteBackIf  = {
    val wb = SingleWarpWriteBackIf(addrWidth = log2Up(registerNum), dataWidth = dataWidth, dataParal = dataParal)
    wbPriorities(wb) = priority
    wb
  }

  override def getLinks(): Seq[Link] = Seq(logic.inPipeLink, logic.readRegLink, logic.outPipeLink)
  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = Seq(logic.outNode)

  val logic = during build new Area {
    val register = Mem.fill(registerNum){Vec.fill(dataParal){Bits(dataWidth bits)}}
    for((addr, value)<- constValueMap){
      for(i <- 0 until dataParal){
        register(addr)(i) init (value(i))
      }
    }

    val wbArbiter = StreamArbiterFactory().lowerFirst.build(SingleWarpWriteBackIfPayload(addrWidth=log2Up(registerNum), dataWidth = dataWidth, dataParal = dataParal) , wbPriorities.size)

    for(((wb, priority), idx) <- wbPriorities.toSeq.sortBy(_._2).zipWithIndex){
      wbArbiter.io.inputs(idx) <> wb
    }
    val wb = wbArbiter.io.output.setCompositeName(wbArbiter, postfix="output").freeRun()
    val wbByteMask = Vec(wb.payload.mask.asBools.map(Mux[Bits](_, wb.payload.strb, 0))).asBits
    register.write(address = wb.payload.addr, data = wb.payload.value, mask = wbByteMask, enable = wb.fire)

    val inNode, readRegNode, readRegOutNode , outNode = new Node
    val inPipeLink = new DirectLink(inNode, readRegNode)
    val readRegLink = new CtrlLink(readRegNode, readRegOutNode)
    val outPipeLink = new StageLink(readRegOutNode, outNode)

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
