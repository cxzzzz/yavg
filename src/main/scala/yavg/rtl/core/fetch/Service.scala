package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import yavg.YavgCoreParam
import yavg.rtl.lib.mem.CoreMemBus

case class FetchIfPayload(cp:YavgCoreParam) extends Bundle{
  val uuid = UInt(cp.uuidWidth bits)
  val wid = UInt(log2Up(cp.warpNum) bits)
  val tmask = Bits(cp.threadNumPerWarp bits)
  val pc = UInt(cp.pcWidth bits)
  val instr = Bits(cp.instrWidth bits)
}

case class FetchIf(cp:YavgCoreParam) extends Stream(FetchIfPayload(cp))

trait FetchService {
  def getICacheIf: CoreMemBus[FetchMemFlags, FetchMemTag]
}
