package yavg.rtl.core.issue.regfile

import spinal.core._
import spinal.lib.Flow
import yavg.isa.RegSrcOperand
import yavg.rtl.lib.pipeline.TypedNode

case class WriteBackCommit(addrWidth: Int, threadNum: Int) extends Bundle {
  val addr = UInt(addrWidth bits)
  val threadMask = Bits(threadNum bits)
}

trait WarpRegfileService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload]
  def wbCommit: Flow[WriteBackCommit]

  def getWarpRegfileValue: Vec[Vec[Bits]]
}
