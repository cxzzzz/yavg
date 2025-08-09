package yavg.core.issue.Scoreboard

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import spinal.lib.{Stream, StreamArbiterFactory, StreamDemux}
import yavg.GlobalParam
import yavg.core.issue.regfile.{SingleWarpRegfilePlugin, SingleWarpWriteBackIf, WriteBackIf, WriteBackIfPayload}
import yavg.isa.{DstOperand, SrcOperand}
import yavg.misc.PipelineService

import scala.collection.mutable

trait ScoreboardService {
  def addSrcOperand(src: SrcOperand): Unit
  def addDstOperand(dst: DstOperand): Unit
  def addWriteBackIf(wb: WriteBackIf): Unit
}

class ScoreboardPlugin(gp:GlobalParam) extends FiberPlugin with ScoreboardService with PipelineService{

  val scoreboards = mutable.ArrayBuffer[SingleWarpScoreboardPlugin]()
  scoreboards.foreach(addService(_))
  val wbDemuxs = mutable.ArrayBuffer[StreamDemux[WriteBackIfPayload]]()
  override def getLinks(): Seq[Link] = Seq()

  override def addSrcOperand(src: SrcOperand): Unit = scoreboards.foreach(_.addSrcOperand(src))
  override def addDstOperand(dst: DstOperand): Unit = scoreboards.foreach(_.addDstOperand(dst))
  override def addWriteBackIf(wb: WriteBackIf): Unit = {
    val demux = new StreamDemux(WriteBackIfPayload(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen , dataParal = gp.threadNumPerWarp, warpNum = gp.warpNum), gp.warpNum)
    wbDemuxs.append(demux)
    demux.io.input <> wb
    demux.io.select := wb.wid
    scoreboards.zipWithIndex.foreach{
      case (scoreboard, i) =>
        val wbIf = new SingleWarpWriteBackIf(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen , dataParal = gp.threadNumPerWarp)
        wbIf.translateFrom(demux.io.outputs(i))(_.assignSomeByName(_))
        scoreboard.addWriteBackIf(wbIf)
    }
  }


}
