package yavg.rtl.core.issue.Scoreboard

import yavg.isa.{DstOperand, SrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.lib.pipeline.TypedNode

trait ScoreboardService {
  def addSrcOperand(src: SrcOperand): Unit
  def addDstOperand(dst: DstOperand): Unit
  def addWriteBackNode(node:TypedNode[WriteBackPayload]): Unit
}
