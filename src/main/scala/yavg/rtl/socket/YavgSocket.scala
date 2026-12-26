package yavg.rtl.socket

import spinal.core._
import spinal.core.fiber.{Fiber, Handle}
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.{DefaultMapping, SizeMapping}
import spinal.lib.{Event, StreamFork, master, slave, traversableOnceBoolPimped}

import yavg.{YavgCoreParam, YavgSocketMap, YavgSocketParam}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.{BaseDcrs, ScheduleService}
import yavg.rtl.lib.bus.CfgPort
import yavg.rtl.lib.bus.simd.{
  MultiBankMem,
  SimdBusCoalescer,
  SimdBusDecoder,
  SimdBusLocalAddrRemapper,
  SimdBusSerializer
}
import yavg.rtl.lib.cache.{ReadOnlyCache, ReadWriteCache}

class YavgSocket(
    val sp: YavgSocketParam,
    addrMapHandle: Handle[YavgSocketMap],
    coreGen: YavgCoreParam => YavgCore
) extends Component {

  def this(
      sp: YavgSocketParam,
      addrMap: YavgSocketMap,
      coreGen: YavgCoreParam => YavgCore
  ) = this(sp, Handle.sync(addrMap), coreGen)

  require(sp.coreNum == 1, s"YavgSocket currently supports coreNum == 1, got ${sp.coreNum}")

  val cores = Seq.fill(sp.coreNum)(coreGen(sp.coreParam))
  val cp = cores.head.cp

  case class Io(memParam: BmbParameter, mmioParam: BmbParameter) extends Bundle {
    val mem = master(Bmb(memParam))
    val mmio = master(Bmb(mmioParam))
    val baseDcrs = slave Stream (BaseDcrs(cp.xlen))
  }
  val io = Handle[Io]

  val logic = Fiber build new Area {
    setName("")

    val addrMap: YavgSocketMap = addrMapHandle.get
    val sharedMemMap: SizeMapping = SizeMapping(addrMap.sharedMemBase, sp.sharedMemSize)
    val socketCtrlMap: SizeMapping = SizeMapping(addrMap.socketCtrlBase, BmbSocketCtrl.byteSize)
    val localMemMap: SizeMapping = addrMap.localMemMap
    val mmioMap: SizeMapping = addrMap.mmioMap

    // Cross-stage routing invariants between stage-1 SimdBusDecoder and stage-2 sub-blocks:
    require(
      socketCtrlMap.base >= mmioMap.base && socketCtrlMap.highestBound <= mmioMap.highestBound,
      s"YavgSocket socketCtrlMap ($socketCtrlMap) must lie completely within mmioMap ($mmioMap)"
    )
    require(
      !localMemMap.overlap(sharedMemMap) && !localMemMap.overlap(mmioMap),
      s"YavgSocket localMemMap ($localMemMap) must not overlap sharedMemMap ($sharedMemMap) or mmioMap ($mmioMap)"
    )

    val localMemOffsetBits: Int = log2Up(localMemMap.size)
    val localStrideLog2Min: Int = localMemOffsetBits - log2Up(sp.totalThreadNum)
    val localStrideLog2Max: Int = localMemOffsetBits - log2Up(sp.coreParam.threadNumPerWarp)

    val simdBusParam = cores.head.host[LoadStoreService].memIf.p

    val iCaches = Seq.tabulate(sp.coreNum) { cidx =>
      new ReadOnlyCache(
        param = sp.iCacheParam,
        cpuParam = cores(cidx).host[FetchService].memIf.p,
        memDataWidth = sp.memDataWidth min sp.iCacheParam.lineBits
      ).setName(s"iCache_$cidx")
    }

    val sharedMem = new MultiBankMem(
      memSize = sharedMemMap.size,
      bankNum = cp.threadNumPerWarp,
      p = simdBusParam
    )

    val simdDecoders = Seq.tabulate(sp.coreNum) { cidx =>
      new SimdBusDecoder(
        p = simdBusParam,
        mappings = Seq(
          sharedMemMap,
          mmioMap,
          DefaultMapping
        )
      ).setName(s"simdDecoder_$cidx")
    }

    val mmioSerializers = Seq.tabulate(sp.coreNum) { cidx =>
      new SimdBusSerializer(simdBusParam).setName(s"mmioSerializer_$cidx")
    }

    val localRemappers = Seq.tabulate(sp.coreNum) { cidx =>
      new SimdBusLocalAddrRemapper(
        p = simdBusParam,
        localMemMap = localMemMap,
        minStrideLog2 = localStrideLog2Min,
        maxStrideLog2 = localStrideLog2Max
      ).setName(s"localRemapper_$cidx")
    }

    val coalescers = Seq.tabulate(sp.coreNum) { cidx =>
      new SimdBusCoalescer(
        inParam = simdBusParam,
        outDataWidth = sp.dCacheParam.lineBits
      ).setName(s"coalescer_$cidx")
    }

    val dCache = new ReadWriteCache(
      param = sp.dCacheParam,
      cpuParam = coalescers.head.outParam
    )

    for (cidx <- 0 until sp.coreNum) {
      iCaches(cidx).io.cpu << cores(cidx).host[FetchService].memIf
      simdDecoders(cidx).io.input << cores(cidx).host[LoadStoreService].memIf
      // LoadStorePlugin registers memIf.cmd via m2sPipe, so SMEM only needs cmdReady isolation.
      sharedMem.io.bus << simdDecoders(cidx).io.outputs(0).removeOffset(sharedMemMap).pipelined(cmdReady = true)
      mmioSerializers(cidx).io.input << simdDecoders(cidx).io.outputs(1).pipelined(cmdValid = true, cmdReady = true)
      localRemappers(cidx).io.input << simdDecoders(cidx).io.outputs(2)
      coalescers(cidx).io.input << localRemappers(cidx).io.output.pipelined(
        cmdValid = true,
        cmdReady = true,
        rspValid = true,
        rspReady = true
      )
    }

    dCache.io.cpu << coalescers.head.io.output.pipelined(cmdReady = true, rspValid = true)

    // 32-bit CTRL/MMIO interconnect: routes serialized MMIO traffic between socketCtrl and external io.mmio.
    val mmioIc = BmbInterconnectGenerator()
    mmioIc.lock.retain()

    val socketCtrlReq, mmioReq = Handle[BmbAccessParameter]
    val socketCtrlBus, mmioBus = Handle[Bmb]
    mmioIc.addSlave(
      accessCapabilities = Handle(BmbSocketCtrl.busCapabilities(dataWidth = cp.xlen)),
      accessRequirements = socketCtrlReq,
      bus = socketCtrlBus,
      mapping = Handle(socketCtrlMap)
    )
    mmioIc.addSlave(
      accessCapabilities = Handle(
        BmbAccessCapabilities(
          addressWidth = cp.addrWidth,
          dataWidth = cp.xlen
        )
      ),
      accessRequirements = mmioReq,
      bus = mmioBus,
      // SimdBusDecoder already filters this branch to mmioMap, so DefaultMapping avoids a dead error slave.
      mapping = Handle(DefaultMapping)
    )

    for (cidx <- 0 until sp.coreNum) {
      val serBus = Handle(mmioSerializers(cidx).io.output)
      mmioIc.addMaster(
        accessRequirements = Handle(mmioSerializers(cidx).outParam.access),
        bus = serBus
      )
      mmioIc.getMaster(serBus).withPerSourceDecoder()
      mmioIc.addConnection(serBus, Seq(socketCtrlBus, mmioBus))
      mmioIc.setPipelining(serBus, socketCtrlBus)(cmdHalfRate = true, rspHalfRate = true)
      mmioIc.setPipelining(serBus, mmioBus)(cmdHalfRate = true, rspHalfRate = true)
    }
    mmioIc.lock.release()

    // Wide main-memory interconnect: arbitrates I-Cache refills and D-Cache traffic onto io.mem.
    val memIc = BmbInterconnectGenerator()
    memIc.lock.retain()

    val memReq = Handle[BmbAccessParameter]
    val memBus = Handle[Bmb]
    memIc.addSlave(
      accessCapabilities = Handle(
        BmbAccessCapabilities(
          addressWidth = cp.addrWidth,
          dataWidth = sp.memDataWidth
        )
      ),
      accessRequirements = memReq,
      bus = memBus,
      mapping = Handle(DefaultMapping)
    )

    for (masterBus <- iCaches.map(_.io.mem) :+ dCache.io.mem) {
      val busHandle = Handle(masterBus)
      memIc.addMaster(
        accessRequirements = Handle(masterBus.p.access),
        bus = busHandle
      )
      memIc.addConnection(busHandle, memBus)
      memIc.setPipelining(busHandle, memBus)(
        cmdValid = true,
        cmdReady = true,
        rspValid = true
      )
    }
    memIc.lock.release()

    val socketCtrl = new BmbSocketCtrl(
      p = socketCtrlReq.get.toBmbParameter(),
      defaultStrideLog2 = localStrideLog2Min,
      strideLog2Width = localRemappers.head.strideLog2Width
    )
    socketCtrlBus.load(socketCtrl.io.bus)
    CfgPort.broadcast(socketCtrl.io.cfg, localRemappers.map(_.io.cfg))

    // Keep io after interconnect lock.release() so *.get resolves finalized interconnect parameters.
    io.load(Io(memReq.get.toBmbParameter(), mmioReq.get.toBmbParameter()))
    memBus.load(io.mem)
    mmioBus.load(io.mmio)

    // Two-phase kernel launch: wait for all cores idle before draining/invalidating caches, then launch.
    val baseDcrsLaunch = new Area {
      val coreBaseDcrs = cores.map(_.host[ScheduleService].baseDcrsIf)
      val cacheInvs = dCache.io.invalidate +: iCaches.map(_.io.invalidate)
      val allCoresReady = coreBaseDcrs.map(_.ready).andR
      val invDone = RegInit(False)

      val invTrigger = Event
      invTrigger.valid := io.baseDcrs.valid && allCoresReady && !invDone
      val forkedInvs = StreamFork(invTrigger, cacheInvs.size, synchronous = false)
      cacheInvs.lazyZip(forkedInvs).foreach(_ << _)
      when(invTrigger.fire) {
        invDone := True
      }

      val forkedBaseDcrs = StreamFork(io.baseDcrs.continueWhen(invDone), sp.coreNum, synchronous = true)
      coreBaseDcrs.lazyZip(forkedBaseDcrs).foreach(_ << _)
      when(io.baseDcrs.fire) {
        invDone := False
      }
    }
  }

  def addrMap: YavgSocketMap = logic.addrMap
  def localStrideLog2Min: Int = logic.localStrideLog2Min
}
