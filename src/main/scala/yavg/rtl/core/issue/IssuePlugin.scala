package yavg.rtl.core.issue

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.{StreamArbiterFactory, StreamDemux}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.lib.pipeline.{ArbiterLink, DemuxLink, TypedNode}
import yavg.rtl.core.issue.Scoreboard.{WarpScoreboardPlugin, ScoreboardService}
import yavg.rtl.core.issue.regfile.{RegfileService, WarpRegfilePlugin, WriteBackPayload}
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.PipelineService

import scala.+:
import scala.collection.mutable
import scala.tools.nsc.MainBench.theCompiler.build

trait IssueService extends RegfileService with ScoreboardService with DispatchService

class IssuePlugin(gp:GlobalParam) extends FiberPlugin with PipelineService with IssueService with RegfileService {

  val scoreboards = for (i <- 0 until gp.warpNum) yield { new WarpScoreboardPlugin(gp.gpRegisterNum).setName(s"scoreboard_$i") }
  val regfiles =  for(i <- 0 until gp.warpNum) yield {new WarpRegfilePlugin(gp.gpRegisterNum, dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp).setName(s"regfile_$i")}
  val dispatch = new DispatchPlugin()

  addService(scoreboards)
  addService(regfiles)
  addService(dispatch)

  override def headNodes(): Seq[Node] = Seq(logic.inNode)
  override def tailNodes(): Seq[Node] = logic.outNodes

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    regfiles.foreach(_.addSrcOperand(src))
    scoreboards.foreach(_.addSrcOperand(src))
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    scoreboards.foreach(_.addDstOperand(dst))
  }


  val wbNodes = mutable.ArrayBuffer[TypedNode[WriteBackPayload]]()
  val wbDemuxLinks = mutable.ArrayBuffer[DemuxLink]()

  override def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload] = {
    val wbNode = new TypedNode(WriteBackPayload(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp))
    val wbDemuxNodes = regfiles.zip(scoreboards).map{
      case (regfile, scoreboard) => {
        val wbDemuxNode = regfile.addWriteBackNode(priority)
        scoreboard.addWriteBackNode(wbDemuxNode)
        wbDemuxNode
      }
    }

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

  override def getRegfileValue = Vec(regfiles.map(_.getWarpRegfileValue))

  val logic = during build new Area{
    val inNode = new Node
    inNode >>DM(inNode(gp.warpId))>> scoreboards.map(_.headNode)
    (scoreboards zip regfiles).foreach{ case (scoreboard, regfile) => scoreboard.tailNode >> regfile.headNode }
    regfiles.map(_.tailNode)  >>A()>> dispatch.headNode
    val outNodes = dispatch.tailNodes

  }
}
