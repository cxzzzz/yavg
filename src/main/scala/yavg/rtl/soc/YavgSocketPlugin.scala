package yavg.rtl.soc

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib.bus.misc.SizeMapping
import yavg.{YavgCoreParam, YavgSocketMap, YavgSocketParam}
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.bus.BmbSocketCtrl
import yavg.rtl.lib.plugin.FiberPlugin

trait YavgSocketService {
  def socket: YavgSocket
  def cores: Seq[YavgCore]
  def setLocalMemMap(map: Handle[SizeMapping]): this.type
}

class YavgSocketPlugin(
    val sp: YavgSocketParam = YavgSocketParam(),
    coreGen: YavgCoreParam => YavgCore = YavgCore.default
) extends FiberPlugin with YavgSocketService with SocPlatformContributor {

  override def isolateComponent: Boolean = false

  private var localMemMap: Handle[SizeMapping] = null
  private val socketHandle = Handle[YavgSocket]

  override def setLocalMemMap(map: Handle[SizeMapping]): this.type = {
    require(localMemMap == null, "YavgSocketPlugin localMemMap is already bound")
    localMemMap = map
    this
  }

  val pre = during init new Area {
    val bus = host[SocBusService]
    val memPort = bus.addMaster(targets = Set(SocBusCategory.MEM))
    val mmioPort = bus.addMaster(targets = Set(SocBusCategory.MMIO))
    val sharedMemMap = bus.reserveMemAddress(sp.sharedMemSize)
    val socketCtrlMap = bus.reserveMmioAddress(BmbSocketCtrl.byteSize)
  }

  // Instantiate YavgSocket after INIT registrations complete and before SETUP unlocks so nested
  // YavgCore FiberComponent plugins enter the normal SETUP/BUILD lifecycle.
  during setupCallback {
    require(localMemMap != null, "YavgSocketPlugin localMemMap is not bound; call setLocalMemMap(...)")
    val bus = host[SocBusService]
    bus.ensureAddressesResolved()
    val addrMap = YavgSocketMap(
      sharedMemBase = pre.sharedMemMap.get.base,
      socketCtrlBase = pre.socketCtrlMap.get.base,
      localMemMap = localMemMap.get,
      mmioMap = bus.mmioMap
    )
    socketHandle.load(new YavgSocket(sp, addrMap, coreGen))
    GlobalData.get.elab.spawnLock.await()
  }

  val logic = during build new Area {
    pre.memPort.connect(socket.io.mem)
    pre.mmioPort.connect(socket.io.mmio)
    socket.io.baseDcrs << host[SocCtrlService].baseDcrs
  }

  override def socket: YavgSocket = socketHandle.get
  override def cores: Seq[YavgCore] = socket.cores

  override protected def localHeaderDefines: Seq[(String, BigInt)] = {
    val cp = sp.coreParam
    Seq(
      "THREAD_NUM_PER_WARP" -> cp.threadNumPerWarp,
      "LOG2_THREAD_NUM_PER_WARP" -> log2Up(cp.threadNumPerWarp),
      "WARP_NUM" -> cp.warpNum,
      "THREAD_NUM" -> sp.totalThreadNum,
      "LOCAL_MEM_SIZE_LOG2" -> socket.localMemOffsetBits,
      "SOCKET_CTRL_BASE_ADDR" -> socket.socketCtrlMap.base,
      "SOCKET_CTRL_LOCAL_MEM_STRIDE_LOG2_OFFSET" -> BmbSocketCtrl.localMemStrideLog2Offset
    )
  }

  override protected def localLinkerRegions: Seq[LinkerRegion] = Seq(
    LinkerRegion("SHARED_MEM", socket.sharedMemMap)
  )

  override def linkerSymbols: Seq[(String, BigInt)] = Seq(
    "__thread_num" -> sp.totalThreadNum,
    "__min_per_thread_local_size" -> (BigInt(1) << socket.localStrideLog2Min)
  )
}
