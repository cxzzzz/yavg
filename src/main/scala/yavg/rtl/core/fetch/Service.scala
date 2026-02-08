package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import yavg.GlobalParam
import yavg.rtl.lib.MemBus

case class FetchIfPayload(gp:GlobalParam) extends Bundle{
  val uuid = UInt(gp.uuidWidth bits)
  val wid = UInt(log2Up(gp.warpNum) bits)
  val tmask = Bits(gp.threadNumPerWarp bits)
  val pc = UInt(gp.pcWidth bits)
  val instr = Bits(gp.instrWidth bits)
}

case class FetchIf(gp:GlobalParam) extends Stream(FetchIfPayload(gp))

trait FetchService {
  def getICacheIf: MemBus[FetchMemFlags, FetchMemTag]
}
