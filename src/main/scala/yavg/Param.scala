package yavg

import spinal.core._
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.misc.pipeline.Payload
import yavg.rtl.lib.cache.CacheParam

case class YavgCoreParam(
    pcWidth: Int = 32,
    threadNumPerWarp: Int = 4,
    warpNum: Int = 8,
    uuidWidth: Int = 0,
    instrWidth: Int = 32,
    xlen: Int = 32,
    gpRegisterNum: Int = 32,
    addrWidth: Int = 32
) extends AreaRoot {
  val iCacheAddWidth = pcWidth
  val instrByte = instrWidth / 8

  val pc = Payload(UInt(pcWidth bits))
  val warpId = Payload(UInt(log2Up(warpNum) bits))
  val threadMask = Payload(Bits(threadNumPerWarp bits))
  val uuid = Payload(UInt(uuidWidth bits))
  val instr = Payload(Bits(instrWidth bits))
}

case class YavgSocketParam(
    coreParam: YavgCoreParam = YavgCoreParam(),
    coreNum: Int = 1,
    sharedMemMap: SizeMapping = SizeMapping(0x8000_0000L, 1024 KiB),
    localMemMap: SizeMapping = SizeMapping(0x8800_0000L, 1024 KiB),
    socketCtrlMap: SizeMapping = SizeMapping(0xfffe_0000L, 32 Bytes),
    mmioMap: SizeMapping = SizeMapping(0xffff_0000L, 32 KiB),
    extMemDataWidth: Int = 256,
    coalescedDataWidth: Int = 256,
    iCacheParam: CacheParam = CacheParam()
) {
  val totalWarpNum: Int = coreNum * coreParam.warpNum
  val totalThreadNum: Int = totalWarpNum * coreParam.threadNumPerWarp
  val localMemOffsetBits: Int = log2Up(localMemMap.size)
  val localStrideLog2Min: Int = localMemOffsetBits - log2Up(totalThreadNum)
  val localStrideLog2Max: Int =
    localMemOffsetBits - log2Up(coreParam.threadNumPerWarp)
}

case class YavgTopParam(
    socketParam: YavgSocketParam = YavgSocketParam(),
    globalMemMap: SizeMapping = SizeMapping(0x9000_0000L, 1024 KiB),
    romMemMap: SizeMapping = SizeMapping(0x0000_0000L, 32 KiB),
    sysCtrlMap: SizeMapping = SizeMapping(0x1_0000_0000L - (1 KiB), 1 KiB),
    uartMap: SizeMapping = SizeMapping(0xffff_0000L, 32 Bytes),
    defaultFreq: HertzNumber = 20 MHz
) {
  def localMemMap: SizeMapping = socketParam.localMemMap
}
