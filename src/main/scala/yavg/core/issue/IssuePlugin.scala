package yavg.core.issue

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.{StreamArbiterFactory, StreamDemux}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.core.issue.Scoreboard.{WarpScoreboardPlugin, WarpScoreboardService}
import yavg.core.issue.regfile.{WarpRegfilePlugin, WarpRegfileService, WriteBackPayload}
import yavg.isa.{DstOperand, SrcOperand}
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin
import yavg.lib.pipeline.{ArbiterLink, DemuxLink, TypedNode}

import scala.+:
import scala.collection.mutable
import scala.tools.nsc.MainBench.theCompiler.build

trait IssueService extends WarpRegfileService with WarpScoreboardService with DispatchService

class IssuePlugin(gp:GlobalParam) extends FiberPlugin with PipelineService with IssueService {

  val scoreboards = for (i <- 0 until gp.warpNum) yield { new WarpScoreboardPlugin(gp.gpRegisterNum).setName(s"scoreboard_$i") }
  val regfiles =  for(i <- 0 until gp.warpNum) yield {new WarpRegfilePlugin(gp.gpRegisterNum, dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp, constValueMap = Map()).setName(s"regfile_$i")}
  val dispatch = new DispatchPlugin()

  addService(scoreboards)
  addService(regfiles)
  addService(dispatch)

  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = logic.outNodes

  override def addSrcOperand(src: SrcOperand): Unit = {
    regfiles.foreach(_.addSrcOperand(src))
    scoreboards.foreach(_.addSrcOperand(src))
  }

  override def addDstOperand(dst: DstOperand): Unit = {
    scoreboards.foreach(_.addDstOperand(dst))
  }


  val wbNodes = mutable.ArrayBuffer[TypedNode[WriteBackPayload]]()
  val wbDemuxLinks = mutable.ArrayBuffer[DemuxLink]()

  override def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload] = {
    val wbNode = new TypedNode(WriteBackPayload(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp))
    val wbDemuxNodes = regfiles.map(_.addWriteBackNode(priority))
    wbNode >>DM(wbNode(gp.warpId))>> wbDemuxNodes
    wbNodes.append(wbNode)
    wbNode
  }

  override def addWriteBackNode(wbNode: TypedNode[WriteBackPayload]): Unit = throw new NoSuchMethodException()

  override def getOutNode(executor: PipelineService): Node = {
    dispatch.getOutNode(executor)
  }

  override def addExecutor(executor: PipelineService, cond: Node => Bool): Unit = {
    dispatch.addExecutor(executor, cond)
  }

  val logic = during build new Area{
    val inNode = new Node
    inNode >>DM(inNode(gp.warpId))>> scoreboards.map(_.getInNode)
    (scoreboards zip regfiles).foreach{ case (scoreboard, regfile) => scoreboard.getOutNode >> regfile.getInNode }
    regfiles.map(_.getOutNode)  >>A()>> dispatch.getInNode
    val outNodes = dispatch.getOutNodes
  }
}
