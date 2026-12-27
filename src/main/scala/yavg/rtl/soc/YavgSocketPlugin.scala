package yavg.rtl.soc

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib.bus.bmb.Bmb
import yavg.{YavgCoreParam, YavgSocketMap, YavgSocketParam}
import yavg.lib.plugin.PluginHost
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.rtl.socket.{BmbSocketCtrl, YavgSocket}

trait YavgSocketService {
  def socket: YavgSocket
  def cores: Seq[YavgCore]
}

class YavgSocketPlugin(
    val sp: YavgSocketParam = YavgSocketParam(),
    coreGen: YavgCoreParam => YavgCore = YavgCore.default,
    val localMemRegion: String = "LOCAL_MEM"
) extends FiberPlugin with YavgSocketService with SocPlatformContributor {

  override def isolateComponent: Boolean = false

  private val addrMapHandle = Handle[YavgSocketMap]
  private val socketHandle = Handle[YavgSocket]

  override def setHost(h: PluginHost): Unit = {
    super.setHost(h)
    socketHandle.load(
      host.rework {
        new YavgSocket(sp, addrMapHandle, coreGen).setName("socket")
      }
    )
  }

  val pre = during setup new Area {
    val bus = host[SocBusService]
    val memPort = bus.addMaster(targets = Set(SocBusCategory.MEM))
    val mmioPort = bus.addMaster(targets = Set(SocBusCategory.MMIO))
    val sharedMemMap = bus.reserveMemAddress(sp.sharedMemSize)
    val socketCtrlMap = bus.reserveMmioAddress(BmbSocketCtrl.byteSize)
  }

  val logic = during build new Area {
    addrMapHandle.load(
      YavgSocketMap(
        sharedMemBase = pre.sharedMemMap.get.base,
        socketCtrlBase = pre.socketCtrlMap.get.base,
        localMemMap = pre.bus.region(localMemRegion).get,
        mmioMap = pre.bus.mmioMap
      )
    )

    val memDecoupled = Bmb(socket.io.mem.p)
    memDecoupled.cmd << socket.io.mem.cmd.decouple()
    socket.io.mem.rsp << memDecoupled.rsp
    pre.memPort.connect(memDecoupled)
    pre.mmioPort.connect(socket.io.mmio)
    socket.io.baseDcrs << host[SocCtrlService].baseDcrs
  }

  override def socket: YavgSocket = socketHandle.get
  override def cores: Seq[YavgCore] = socket.cores

  override protected def localHeaderDefines: Seq[(String, BigInt)] = {
    val cp = sp.coreParam
    val localMemSize = pre.bus.region(localMemRegion).get.size
    Seq(
      "THREAD_NUM_PER_WARP" -> cp.threadNumPerWarp,
      "LOG2_THREAD_NUM_PER_WARP" -> log2Up(cp.threadNumPerWarp),
      "WARP_NUM" -> cp.warpNum,
      "THREAD_NUM" -> sp.totalThreadNum,
      "LOCAL_MEM_SIZE_LOG2" -> log2Up(localMemSize),
      "SOCKET_CTRL_BASE_ADDR" -> pre.socketCtrlMap.get.base,
      "SOCKET_CTRL_LOCAL_MEM_STRIDE_LOG2_OFFSET" -> BmbSocketCtrl.localMemStrideLog2Offset
    )
  }

  override protected def localLinkerRegions: Seq[LinkerRegion] = Seq(
    LinkerRegion("SHARED_MEM", pre.sharedMemMap.get)
  )

  override def linkerSymbols: Seq[(String, BigInt)] = Seq(
    "__thread_num" -> sp.totalThreadNum,
    "__min_per_thread_local_size" -> (BigInt(1) << socket.localStrideLog2Min)
  )
}
