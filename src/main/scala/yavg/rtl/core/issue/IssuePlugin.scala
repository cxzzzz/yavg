package yavg.rtl.core.issue

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.lib.pipeline.{DemuxLink, NoPayloadArea, TypedNode}
import yavg.rtl.core.issue.scoreboard.{BitmapWarpScoreboardPlugin, ScoreboardService, WarpScoreboardService}
import yavg.rtl.core.issue.regfile.{RegfileService, WarpRegfilePlugin, WriteBackPayload}
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.PipelineService

import scala.+:
import scala.collection.mutable
import scala.tools.nsc.MainBench.theCompiler.build

trait IssueService extends RegfileService with ScoreboardService with DispatchService{
}

class IssuePlugin(cp:YavgCoreParam, scoreboardGen: =>  FiberPlugin with PipelineService with WarpScoreboardService) extends FiberPlugin with PipelineService with IssueService{

  val scoreboards = for (i <- 0 until cp.warpNum) yield { scoreboardGen.setName(s"scoreboard_$i") }
  val regfiles =  for(i <- 0 until cp.warpNum) yield {new WarpRegfilePlugin(cp.gpRegisterNum, dataWidth = cp.xlen, dataParal = cp.threadNumPerWarp).setName(s"regfile_$i")}
  val dispatch = new DispatchPlugin()

  withPriority( (scoreboards.map(_.priority) ++ regfiles.map(_.priority) :+ dispatch.priority).max + 1 )

  addService(scoreboards)
  addService(regfiles)
  addService(dispatch)

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = logic.outNodes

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
    val wbNode = new TypedNode(WriteBackPayload(addrWidth = log2Up(cp.gpRegisterNum), dataWidth = cp.xlen, dataParal = cp.threadNumPerWarp))
    val wbDemuxNodes = regfiles.zip(scoreboards).map{
      case (regfile, scoreboard) => {
        val wbDemuxNode = regfile.addWriteBackNode(priority)
        scoreboard.addWriteBackNode(wbDemuxNode)
        wbDemuxNode
      }
    }

    wbNode >>DemuxL(wbNode(cp.warpId))>> wbDemuxNodes
    wbNodes.append(wbNode)
    wbNode
  }

  override def addWriteBackNode(rd: RegDstOperand, priority: Int): TypedNode[NoPayloadArea] = {
    val postWbNode = this.addWriteBackNode(priority)
    val wbNode = new TypedNode(NoPayloadArea())
    wbNode >>CtrlL()>>  postWbNode
    wbNode.down.asInstanceOf[CtrlLink].throwWhen(!wbNode(rd.valid))
    wbNode(postWbNode.addr) := wbNode(rd.addr)
    wbNode(postWbNode.value) := Vec((0 until cp.threadNumPerWarp).map(wbNode(rd.value, _)))
    wbNode(postWbNode.mask) := wbNode(cp.threadMask)
    wbNode(postWbNode.strb) := wbNode(rd.strb)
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
    inNode >>DemuxL(inNode(cp.warpId))>> scoreboards.map(_.headNode)
    (scoreboards zip regfiles).foreach{ case (scoreboard, regfile) => scoreboard.tailNode >> regfile.headNode }
    regfiles.map(_.tailNode)  >>ArbiterL()>> dispatch.headNode
    val outNodes = dispatch.tailNodes

  }
}
