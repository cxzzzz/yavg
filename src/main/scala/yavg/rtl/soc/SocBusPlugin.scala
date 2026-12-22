package yavg.rtl.soc

import scala.collection.mutable.ArrayBuffer

import spinal.core._
import spinal.core.fiber.{Handle, Lock}
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.{AddressMapping, SizeMapping}
import yavg.YavgSocParam
import yavg.rtl.lib.plugin.FiberPlugin

class SocBusPlugin(val socParam: YavgSocParam = YavgSocParam())
    extends FiberPlugin with SocBusService {

  require(
    !AddressMapping.verifyOverlapping(Seq(memMap, mmioMap)),
    s"SocBusPlugin memMap ($memMap) and mmioMap ($mmioMap) must not overlap"
  )

  override def isolateComponent: Boolean = false

  override val topologyLock: Lock = Lock()
  override val pipelineLock: Lock = Lock()

  val pre = during init {
    topologyLock.retain()
  }

  private case class AllocRequest(
      category: SocBusCategory,
      size: BigInt,
      priority: Int,
      regOrder: Int,
      mapping: Handle[SizeMapping],
      addressWidthOpt: Option[Int],
      onMapped: SizeMapping => Unit
  ) {
    val alignedSpan: BigInt = BigInt(1) << addressWidthOpt.fold(log2Up(size))(_ max log2Up(size))
  }

  private class SlaveEntry(
      val category: SocBusCategory,
      val capabilities: BmbAccessCapabilities,
      val mapping: Handle[SizeMapping]
  ) extends SocSlavePort {
    val accessReq: Handle[BmbAccessParameter] = Handle[BmbAccessParameter]
    val bus: Handle[Bmb] = Handle[Bmb]
    private var _simBackend: Option[SocSlaveSimBackend] = None

    override def bmbParam: BmbParameter = accessReq.get.toBmbParameter()
    override def connect(slaveBus: Bmb): Unit = bus.load(slaveBus)
    override def setSimBackend(backend: SocSlaveSimBackend): this.type = {
      _simBackend = Some(backend)
      this
    }
    override def simBackend: Option[SocSlaveSimBackend] = _simBackend
  }

  private class MasterEntry(val targets: Set[SocBusCategory]) extends SocMasterPort {
    val accessReq: Handle[BmbAccessParameter] = Handle[BmbAccessParameter]
    override val bus: Handle[Bmb] = Handle[Bmb]

    override def connect(masterBus: Bmb): Unit = {
      accessReq.load(masterBus.p.access)
      bus.load(masterBus)
    }
  }

  private val allocReqs = ArrayBuffer[AllocRequest]()
  private val slaveEntries = ArrayBuffer[SlaveEntry]()
  private val masterEntries = ArrayBuffer[MasterEntry]()
  private var regSeq = 0
  private var addressesResolved = false
  private var _ic: BmbInterconnectGenerator = _

  override def ic: BmbInterconnectGenerator = {
    require(_ic != null, "SocBusService.ic accessed before SocBusPlugin build phase")
    _ic
  }

  override def masters: Seq[SocMasterPort] = masterEntries.toSeq
  override def slaves: Seq[SocSlavePort] = slaveEntries.toSeq

  private def registerAlloc(
      category: SocBusCategory,
      size: BigInt,
      priority: Int,
      addressWidthOpt: Option[Int],
      onMapped: SizeMapping => Unit = _ => ()
  ): Handle[SizeMapping] = {
    require(!addressesResolved, "SoC bus allocations must be registered in `during init`")
    addressWidthOpt.foreach { aw =>
      require((BigInt(1) << aw) >= size, s"Slave addressWidth=$aw cannot cover size=$size")
    }
    val h = Handle[SizeMapping]
    allocReqs += AllocRequest(category, size, priority, regSeq, h, addressWidthOpt, onMapped)
    regSeq += 1
    h
  }

  override def addMemSlave(
      size: BigInt,
      capabilities: BmbAccessCapabilities,
      priority: Int = 0,
      onMapped: SizeMapping => Unit = _ => ()
  ): SocSlavePort = {
    val mapping = registerAlloc(SocBusCategory.MEM, size, priority, Some(capabilities.addressWidth), onMapped)
    val entry = new SlaveEntry(SocBusCategory.MEM, capabilities, mapping)
    slaveEntries += entry
    entry
  }

  override def addMmioSlave(
      size: BigInt,
      capabilities: BmbAccessCapabilities,
      priority: Int = 0
  ): SocSlavePort = {
    val mapping = registerAlloc(SocBusCategory.MMIO, size, priority, Some(capabilities.addressWidth))
    val entry = new SlaveEntry(SocBusCategory.MMIO, capabilities, mapping)
    slaveEntries += entry
    entry
  }

  override def reserveMemAddress(size: BigInt, priority: Int = 0): Handle[SizeMapping] =
    registerAlloc(SocBusCategory.MEM, size, priority, None)

  override def reserveMmioAddress(size: BigInt, priority: Int = 0): Handle[SizeMapping] =
    registerAlloc(SocBusCategory.MMIO, size, priority, None)

  override def addMaster(targets: Set[SocBusCategory]): SocMasterPort = {
    require(_ic == null, "SoC bus masters must be registered in `during init`")
    require(targets.nonEmpty, "SocBusService.addMaster requires at least one target category")
    val entry = new MasterEntry(targets)
    masterEntries += entry
    entry
  }

  private def alignUp(v: BigInt, alignment: BigInt): BigInt = {
    val rem = v % alignment
    if (rem == 0) v else v + (alignment - rem)
  }

  private def allocateMap(region: SizeMapping, reqs: Seq[AllocRequest]): Unit = {
    val sorted = reqs.sortBy(r => (-r.priority, -r.alignedSpan, r.regOrder))
    var cursor = region.base
    sorted.foreach { req =>
      val base = alignUp(cursor, req.alignedSpan)
      val sm = SizeMapping(base, req.size)
      require(sm.highestBound <= region.highestBound, s"Allocation $sm exceeds SoC region $region")
      cursor = base + req.size
      req.mapping.load(sm)
      req.onMapped(sm)
    }
  }

  override def ensureAddressesResolved(): Unit = {
    if (!addressesResolved) {
      addressesResolved = true
      allocateMap(memMap, allocReqs.filter(_.category == SocBusCategory.MEM).toSeq)
      allocateMap(mmioMap, allocReqs.filter(_.category == SocBusCategory.MMIO).toSeq)
    }
  }

  // Ensure SETUP exists in Fiber.startLock so setupCallback fires right after INIT completes.
  private val setupAnchor = during setup {}

  during setupCallback {
    ensureAddressesResolved()
  }

  val logic = during build new Area {
    ensureAddressesResolved()
    _ic = BmbInterconnectGenerator()
    _ic.lock.retain()

    masterEntries.foreach { m =>
      _ic.addMaster(accessRequirements = m.accessReq, bus = m.bus)
    }

    slaveEntries.foreach { s =>
      _ic.addSlave(
        accessCapabilities = Handle(s.capabilities),
        accessRequirements = s.accessReq,
        bus = s.bus,
        mapping = Handle(s.mapping.get)
      )
    }

    masterEntries.foreach { m =>
      val targetSlaves = slaveEntries.filter(s => m.targets.contains(s.category)).map(_.bus).toSeq
      require(targetSlaves.nonEmpty, s"SoC BMB master with targets=${m.targets} matched no slaves")
      _ic.addConnection(m.bus, targetSlaves)
    }

    topologyLock.release()
    pipelineLock.await()
    _ic.lock.release()
  }
}
