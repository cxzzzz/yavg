package yavg.rtl.core.issue

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.{
  RegfilePlugin,
  RegfileService,
  WriteBackPayload
}
import yavg.rtl.core.issue.scoreboard.WarpScoreboardService
import yavg.rtl.lib.pipeline.{NoPayloadArea, PipelineService, TypedNode}
import yavg.rtl.lib.plugin.FiberPlugin

trait IssueService extends RegfileService with DispatchService

class IssuePlugin(
    cp: YavgCoreParam,
    scoreboardGen: => FiberPlugin with PipelineService with WarpScoreboardService,
    instrBufDepth: Int = 2
) extends FiberPlugin
    with PipelineService
    with IssueService {

  val instrBuffer = new InstrBufferPlugin(cp, instrBufDepth)
  val scoreboards = for (i <- 0 until cp.warpNum) yield {
    scoreboardGen.setName(s"scoreboard_$i")
  }
  val regfile = new RegfilePlugin(cp)
  val dispatch = new DispatchPlugin()

  scoreboards.zipWithIndex.foreach { case (scoreboard, i) =>
    scoreboard.addWriteBackCommit(regfile.wbCommit(i))
  }

  withPriority(
    (scoreboards.map(
      _.priority
    ) :+ instrBuffer.priority :+ regfile.priority :+ dispatch.priority).max + 1
  )

  addService(instrBuffer)
  addService(scoreboards)
  addService(regfile)
  addService(dispatch)

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = logic.outNodes

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    regfile.addSrcOperand(src)
    scoreboards.foreach(_.addSrcOperand(src))
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    scoreboards.foreach(_.addDstOperand(dst))
  }

  override def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload] =
    regfile.addWriteBackNode(priority)

  override def addWriteBackNode(
      rd: RegDstOperand,
      priority: Int
  ): TypedNode[NoPayloadArea] =
    regfile.addWriteBackNode(rd, priority)

  override def getOutNode(executor: PipelineService): Node = {
    dispatch.getOutNode(executor)
  }

  override def addExecutor(
      executor: PipelineService,
      cond: Node => Bool
  ): Unit = {
    dispatch.addExecutor(executor, cond)
  }

  override def setRegfileSimPublic(): Unit = regfile.setRegfileSimPublic()

  override def readRegfileSim(warpId: Int, threadId: Int, addr: Int): BigInt =
    regfile.readRegfileSim(warpId, threadId, addr)

  val logic = during build new Area {
    val inNode = Node()
    inNode >> DemuxL(inNode(cp.warpId)) >> instrBuffer.headNodes
    instrBuffer.tailNodes.zip(scoreboards).foreach { case (out, sb) =>
      out >> sb.headNode
    }
    scoreboards.map(_.tailNode) >> ArbiterL() >> regfile.headNode
    regfile.tailNode >> DecoupleL() >> dispatch.headNode
    val outNodes = dispatch.tailNodes
  }
}
