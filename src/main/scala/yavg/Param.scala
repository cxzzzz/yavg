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
    sharedMemSize: BigInt = 1024 KiB,
    memDataWidth: Int = 128,
    iCacheParam: CacheParam = CacheParam(sizeBytes = 4 * 1024, lineBytes = 32, ways = 2, mshrCount = 2, waitCount = 4),
    dCacheParam: CacheParam = CacheParam(sizeBytes = 16 * 1024, lineBytes = 32, ways = 2, mshrCount = 8, waitCount = 16)
) {
  val totalWarpNum: Int = coreNum * coreParam.warpNum
  val totalThreadNum: Int = totalWarpNum * coreParam.threadNumPerWarp
}

case class YavgSocketMap(
    sharedMemBase: BigInt,
    socketCtrlBase: BigInt,
    localMemMap: SizeMapping,
    mmioMap: SizeMapping
)

case class YavgSocParam(
    memMap: SizeMapping = SizeMapping(0x0000_0000L, 2 GiB),
    mmioMap: SizeMapping = SizeMapping(0xffff_0000L, 64 KiB)
)
