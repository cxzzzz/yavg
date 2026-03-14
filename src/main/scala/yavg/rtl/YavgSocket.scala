package yavg.rtl

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.bus.bmb.Bmb
import spinal.lib.bus.misc.{DefaultMapping, SizeMapping}
import spinal.lib.{NoData, StreamFork, master, slave}
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.{BaseDcrs, ScheduleService}
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusArbiter, CoreMemBusDecoder, MultiBankMem}

import scala.collection.mutable.LinkedHashMap

class YavgSocket(sp: YavgSocketParam, coreGen: (YavgCoreParam) => YavgCore) extends Component{

  assert(sp.coreNum == 1)
  val cores = Seq.fill(sp.coreNum)(coreGen(sp.coreParam))
  //TODO: how to remove this?
  cores.foreach{
    core=>core.rework{
      core.host[LoadStoreService].memIf
      core.host[FetchService].memIf
      core.host[ScheduleService].baseDcrsIf
    }
  }

  val cp = cores.head.cp
  val sharedMemMap = sp.sharedMemMap

  val dataBusConfig = cores.head.host[LoadStoreService].memIf.head.config
  val dataBusNum = cores.head.host[LoadStoreService].memIf.size
  val instrBusConfig = cores.head.host[FetchService].memIf.config

  val busConfig = dataBusConfig.copy(flagsGen = NoData, tagGen = Bits(
    dataBusConfig.tagGen.getBitsWidth max instrBusConfig.tagGen.getBitsWidth bits
  )
  )

  val sharedMem = new MultiBankMem(
    memSize = sharedMemMap.size,
    bankNum = dataBusNum,
    portNum = dataBusNum * sp.coreNum,
    busConfig = dataBusConfig.copy(addrWidth = log2Up(sharedMemMap.size))
  )

  val defaultDataMemBuses = Seq.fill(dataBusNum * sp.coreNum)(CoreMemBus(dataBusConfig))

  val dataMaps = LinkedHashMap(
    sharedMemMap -> sharedMem.io.bus,
    DefaultMapping -> defaultDataMemBuses
  )

  val instrMemBuses = Seq.fill(sp.coreNum)(CoreMemBus(busConfig))
  for( cidx <- 0 until sp.coreNum){
    val coreMemIf = cores(cidx).host[FetchService].memIf.removeFlags.castTagToBits(busConfig.tagGen.getBitsWidth)
    instrMemBuses(cidx).req <-< coreMemIf.req
    coreMemIf.rsp <-< instrMemBuses(cidx).rsp
  }

  // data bus decoder
  for( cidx <- 0 until sp.coreNum){
    for( bidx <- 0 until dataBusNum){
      val dataBusDecoder = new CoreMemBusDecoder(
        config = dataBusConfig,
        maps = dataMaps.keys.toSeq,
      )
      val coreMemIf = cores(cidx).host[LoadStoreService].memIf(bidx)
      dataBusDecoder.io.input.req <-< coreMemIf.req
      coreMemIf.rsp <-< dataBusDecoder.io.input.rsp

      for((mem,idx) <- dataMaps.values.toList.zipWithIndex){
        val memBus = mem(cidx * dataBusNum + bidx)
        val memAddrWidth = memBus.config.addrWidth
        dataBusDecoder.io.outputs(idx).resizeAddr(memAddrWidth) >> memBus
      }
    }
  }

  val arbiteredBus = CoreMemBusArbiter(
    defaultDataMemBuses.map(_.removeFlags) ++ instrMemBuses
  ).castTagToBits()

  val io = new Bundle {
    val mem = master(new CoreMemBus(arbiteredBus.config))
    val baseDcrs = slave Stream(BaseDcrs(cp.xlen))
  }
  arbiteredBus >> io.mem


  val forkedBaseDcrs = StreamFork(io.baseDcrs, sp.coreNum, synchronous = true)
  for(cidx <- 0 until sp.coreNum){
    cores(cidx).host[ScheduleService].baseDcrsIf << forkedBaseDcrs(cidx)
  }
}
