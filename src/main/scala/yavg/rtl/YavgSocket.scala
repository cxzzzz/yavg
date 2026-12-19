package yavg.rtl

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.DefaultMapping
import spinal.lib.{StreamFork, master, slave}
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.{BaseDcrs, ScheduleService}
import yavg.rtl.lib.bus.{BmbLocalAddrRemapper, BmbSocketCtrl, CfgPort, MultiBankMem}
import yavg.rtl.lib.cache.ReadOnlyCache

class YavgSocket(sp: YavgSocketParam, coreGen: YavgCoreParam => YavgCore)
    extends Component {

  assert(sp.coreNum == 1)
  val cores = Seq.fill(sp.coreNum)(coreGen(sp.coreParam))

  val cp = cores.head.cp
  val sharedMemMap = sp.sharedMemMap

  private val dataBusParam = cores.head.host[LoadStoreService].memIf.head.p
  private val dataBusNum = cores.head.host[LoadStoreService].memIf.size

  val iCaches = Seq.tabulate(sp.coreNum) { cidx =>
    val cache = new ReadOnlyCache(
      param = sp.iCacheParam,
      cpuParam = cores(cidx).host[FetchService].memIf.p,
      memDataWidth = dataBusParam.access.dataWidth
    ).setName(s"iCache_$cidx")
    cache.io.cpu << cores(cidx).host[FetchService].memIf
    cache
  }

  private val smemParam = dataBusParam.copy(
    access = dataBusParam.access.copy(addressWidth = log2Up(sharedMemMap.size))
  )
  val sharedMem = new MultiBankMem(
    memSize = sharedMemMap.size,
    bankNum = dataBusNum,
    portNum = dataBusNum * sp.coreNum,
    busParam = smemParam
  )

  private val ic = BmbInterconnectGenerator()
  ic.lock.retain()

  private val smemCap = Handle(
    MultiBankMem.busCapabilities(
      memSize = sharedMemMap.size,
      dataWidth = dataBusParam.access.dataWidth
    )
  )

  private val socketCtrlReq = Handle[BmbAccessParameter]
  private val socketCtrlBus = Handle[Bmb]
  ic.addSlave(
    accessCapabilities = Handle(
      BmbSocketCtrl.busCapabilities(
        addressWidth = log2Up(sp.socketCtrlMap.size),
        dataWidth = dataBusParam.access.dataWidth
      )
    ),
    accessRequirements = socketCtrlReq,
    bus = socketCtrlBus,
    mapping = Handle(sp.socketCtrlMap)
  )

  private val extMemReq = Handle[BmbAccessParameter]
  private val extMemBus = Handle[Bmb]
  ic.addSlave(
    accessCapabilities = Handle(
      BmbAccessCapabilities(
        addressWidth = cp.addrWidth,
        dataWidth = dataBusParam.access.dataWidth
      )
    ),
    accessRequirements = extMemReq,
    bus = extMemBus,
    mapping = Handle(DefaultMapping)
  )

  private val localCfgHandles =
    Seq.fill(sp.coreNum * dataBusNum)(Handle[CfgPort[UInt]])

  for (cidx <- 0 until sp.coreNum) {
    val iCacheBus = Handle(iCaches(cidx).io.mem)
    ic.addMaster(
      accessRequirements = Handle(iCaches(cidx).memParam.access),
      bus = iCacheBus
    )
    ic.addConnection(iCacheBus, extMemBus)
    ic.setPipelining(iCacheBus, extMemBus)(
      cmdValid = true,
      cmdReady = true,
      rspValid = true
    )

    for (bidx <- 0 until dataBusNum) {
      val portIdx = cidx * dataBusNum + bidx
      val lsuBus = Handle(cores(cidx).host[LoadStoreService].memIf(bidx))
      val smemBus = Handle(sharedMem.io.bus(portIdx))

      ic.addMaster(
        accessRequirements = Handle(dataBusParam.access),
        bus = lsuBus
      )
      ic.getMaster(lsuBus).withPerSourceDecoder()

      ic.addSlave(
        accessCapabilities = smemCap,
        accessRequirements = Handle[BmbAccessParameter],
        bus = smemBus,
        mapping = Handle(sharedMemMap)
      )

      ic.addConnection(lsuBus, Seq(smemBus, socketCtrlBus, extMemBus))
      ic.setPipelining(lsuBus, smemBus)(
        cmdValid = true,
        cmdReady = true,
        rspValid = true,
        rspReady = true
      )
      ic.setPipelining(lsuBus, socketCtrlBus)(
        cmdHalfRate = true,
        rspHalfRate = true
      )
      ic.setConnector(lsuBus, extMemBus) { (m, s) =>
        val remapper = new BmbLocalAddrRemapper(
          p = m.p,
          localMemMap = sp.localMemMap,
          minStrideLog2 = sp.localStrideLog2Min,
          maxStrideLog2 = sp.localStrideLog2Max
        ).setName(s"localRemapper_${cidx}_${bidx}")
        localCfgHandles(portIdx).load(remapper.io.cfg)
        remapper.io.input << m
        s << remapper.io.output.pipelined(
          cmdValid = true,
          cmdReady = true,
          rspValid = true,
          rspReady = true
        )
      }
    }
  }
  ic.lock.release()

  val socketCtrl = new BmbSocketCtrl(
    p = socketCtrlReq.get.toBmbParameter(),
    defaultStrideLog2 = sp.localStrideLog2Min,
    strideLog2Width = log2Up(sp.localStrideLog2Max + 1)
  )
  socketCtrlBus.load(socketCtrl.io.bus)

  // Keep io after ic.lock.release() so extMemReq.get resolves the finalized interconnect topology.
  val io = new Bundle {
    val mem = master(Bmb(extMemReq.get.toBmbParameter()))
    val baseDcrs = slave Stream (BaseDcrs(cp.xlen))
  }
  extMemBus.load(io.mem)

  // Must run after extMemBus.load so setConnector(lsuBus, extMemBus) populates localCfgHandles.
  CfgPort.broadcast(socketCtrl.io.cfg, localCfgHandles.map(_.get))

  val forkedBaseDcrs = StreamFork(io.baseDcrs, sp.coreNum, synchronous = true)
  for (cidx <- 0 until sp.coreNum) {
    iCaches(cidx).io.invalidate := forkedBaseDcrs(cidx).fire
    cores(cidx).host[ScheduleService].baseDcrsIf << forkedBaseDcrs(cidx)
  }
}
