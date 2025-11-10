package yavg.rtl.core.issue.regfile

import spinal.core._
import yavg.isa.RegSrcOperand
import yavg.rtl.lib.pipeline.TypedNode

trait WarpRegfileService {
  def addSrcOperand(src:RegSrcOperand): Unit
  def addWriteBackNode(priority:Int): TypedNode[WriteBackPayload]

  def getWarpRegfileValue: Vec[Vec[Bits]]
}
