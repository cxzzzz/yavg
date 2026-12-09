package yavg.rtl.core.issue.scoreboard

import spinal.lib.Flow
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackCommit

trait WarpScoreboardService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addDstOperand(dst: RegDstOperand): Unit
  def addWriteBackCommit(commit: => Flow[WriteBackCommit]): Unit
}

