package yavg.rtl.core.issue.scoreboard

import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.lib.pipeline.TypedNode

trait ScoreboardService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addDstOperand(dst: RegDstOperand): Unit
  def addWriteBackNode(node:TypedNode[WriteBackPayload]): Unit
}

trait WarpScoreboardService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addDstOperand(dst: RegDstOperand): Unit
  def addWriteBackNode(node:TypedNode[WriteBackPayload]): Unit
}

