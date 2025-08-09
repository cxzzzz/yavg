package yavg.core.issue

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.{StreamArbiterFactory, StreamDemux}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.core.issue.Scoreboard.{ScoreboardService, SingleWarpScoreboardPlugin}
import yavg.core.issue.regfile.{RegfileService, SingleWarpRegfilePlugin, SingleWarpWriteBackIf, SingleWarpWriteBackIfPayload, WriteBackIf}
import yavg.isa.{DstOperand, SrcOperand}
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin
import yavg.lib.pipeline.{ArbiterLink, DemuxLink}

import scala.+:
import scala.collection.mutable
import scala.tools.nsc.MainBench.theCompiler.build

trait IssueService extends RegfileService with ScoreboardService with DispatchService

class IssuePlugin(gp:GlobalParam) extends FiberPlugin with PipelineService with IssueService {

  val scoreboards = for (i <- 0 until gp.warpNum) yield { new SingleWarpScoreboardPlugin(gp.gpRegisterNum).setName(s"scoreboard_$i") }
  val regfiles =  for(i <- 0 until gp.warpNum) yield {new SingleWarpRegfilePlugin(gp.gpRegisterNum, dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp, constValueMap = Map()).setName(s"regfile_$i")}
  val dispatch = new DispatchPlugin()

  addService(scoreboards)
  addService(regfiles)
  addService(dispatch)


  override def getLinks(): Seq[Link] =  (logic.demuxLink +: logic.directLinks) ++ Seq(logic.arbLink) ++ logic.outLinks
  override def getInNodes(): Seq[Node] = Seq(inNode)
  override def getOutNodes(): Seq[Node] = logic.outNodes

  override def addSrcOperand(src: SrcOperand): Unit = {
    regfiles.foreach(_.addSrcOperand(src))
    scoreboards.foreach(_.addSrcOperand(src))
  }

  override def addDstOperand(dst: DstOperand): Unit = {
    scoreboards.foreach(_.addDstOperand(dst))
  }


  val wbIfs = mutable.ArrayBuffer[WriteBackIf]()
  override def addWriteBackIf(priority: Int): WriteBackIf = {
    val wb = new WriteBackIf(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp,warpNum = gp.warpNum)
    val demux = new StreamDemux(new SingleWarpWriteBackIfPayload(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp), gp.warpNum)
    demux.io.select := wb.wid
    demux.io.input.translateFrom(wb)(_.assignAllByName(_))

    val perWarpWbIfs = regfiles.map(_.addWriteBackIf(priority))
    (demux.io.outputs zip perWarpWbIfs).foreach{case (demuxOutput, perWarpWbIf) => demuxOutput >> perWarpWbIf }
    wbIfs += wb
    wb
  }

  override def addWriteBackIf(wb: WriteBackIf): Unit = throw new NoSuchMethodException("addWriteBackIf(wb: WriteBackIf)")

  override def getOutNode(executor: PipelineService): Node = {
    dispatch.getOutNode(executor)
  }

  override def addExecutor(executor: PipelineService, cond: Node => Bool): Unit = {
    dispatch.addExecutor(executor, cond)
  }

  val inNode = new Node

  val logic = during build new Area{
    val demuxLink = new DemuxLink(inNode, scoreboards.flatMap(_.getLinks().head.ups))(inNode(gp.WID))
    val directLinks = (scoreboards zip regfiles).map{
      case (scoreboard, regfile) =>
        val link = new DirectLink(scoreboard.getOutNode, regfile.getInNode)
        link
    }
    val arbLink = new ArbiterLink()(regfiles.map(_.getOutNode), dispatch.getInNode)

    val outNodes = Seq.fill(dispatch.getOutNodes.size){new Node}
    val outLinks = (dispatch.getOutNodes zip outNodes).map{
      case (from , to) => new DirectLink(from, to)
    }
  }
}
