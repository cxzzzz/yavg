package yavg

import spinal.core._
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.misc.pipeline.Payload
import yavg.rtl.core.YavgCore
case class YavgSocketParam(
                          coreParam: YavgCoreParam = YavgCoreParam(),
                          coreNum: Int = 1,
                          sharedMemMap: SizeMapping = SizeMapping(0x80000000L ,1024*1024),
                          )

case class YavgCoreParam(
                        pcWidth:Int = 32,
                        threadNumPerWarp:Int = 4,
                        warpNum:Int = 4,
                        uuidWidth:Int = 44,
                        instrWidth:Int = 32,
                        xlen: Int = 32,
                        gpRegisterNum: Int = 32,
                        dCacheDataWidth: Int = 32,
                        addrWidth: Int = 32,
                 ) extends AreaRoot {
  val iCacheAddWidth = pcWidth
  val barrierNum: Int = warpNum / 2
  val instrByte = instrWidth/ 8


  val pc = Payload(UInt(pcWidth bits))
  val warpId = Payload(UInt(log2Up(warpNum) bits))
  val threadMask = Payload(Bits(threadNumPerWarp bits))
  val uuid = Payload(UInt(uuidWidth bits))
  val instr = Payload(Bits(instrWidth bits))
}
