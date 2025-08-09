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