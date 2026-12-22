package yavg.rtl.soc

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.{AddressMapping, SizeMapping}
import yavg.YavgSocParam
import yavg.rtl.lib.plugin.FiberPlugin

object SocBusPlugin {
  type PipeliningPolicy = (BmbInterconnectGenerator, Seq[SocMasterPort], Seq[SocSlavePort]) => Unit

  val defaultPipelining: PipeliningPolicy = (ic, masters, _) => {
    masters.foreach { m =>
      if (m.targets == Set(SocBusCategory.MEM)) {
        ic.setPipelining(m.bus)(
          cmdValid = true,
          cmdReady = true,
          rspValid = true,
          rspReady = true
        )
      } else {
        ic.setPipelining(m.bus)(
          cmdHalfRate = true,
          rspHalfRate = true
        )
      }
    }
  }
}

class SocBusPlugin(
    val socParam: YavgSocParam = YavgSocParam(),
    pipelining: SocBusPlugin.PipeliningPolicy = SocBusPlugin.defaultPipelining
) extends FiberPlugin with SocBusService {

  require(
    !AddressMapping.verifyOverlapping(Seq(memMap, mmioMap)),
    s"SocBusPlugin memMap ($memMap) and mmioMap ($mmioMap) must not overlap"
  )

  override def isolateComponent: Boolean = false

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
  private val regions = mutable.LinkedHashMap[String, Handle[SizeMapping]]()
  private var regSeq = 0
  private var addressesResolved = false

  override def masters: Seq[SocMasterPort] = masterEntries.toSeq
  override def slaves: Seq[SocSlavePort] = slaveEntries.toSeq

  override def registerRegion(name: String, mapping: Handle[SizeMapping]): Unit = {
    require(!addressesResolved, "SoC memory regions must be registered in `during setup`")
    require(name.nonEmpty, "SoC memory region name must be non-empty")
    require(!regions.contains(name), s"Duplicate SoC memory region '$name'")
    regions(name) = mapping
  }

  override def region(name: String): Handle[SizeMapping] =
    regions.getOrElse(
      name,
      throw new IllegalArgumentException(s"Required SoC memory region '$name' is not registered")
    )

  private def registerAlloc(
      category: SocBusCategory,
      size: BigInt,
      priority: Int,
      addressWidthOpt: Option[Int],
      onMapped: SizeMapping => Unit = _ => ()
  ): Handle[SizeMapping] = {
    require(!addressesResolved, "SoC bus allocations must be registered in `during setup`")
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
    require(!addressesResolved, "SoC bus masters must be registered in `during setup`")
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

  private def resolveAddresses(): Unit = {
    if (!addressesResolved) {
      addressesResolved = true
      allocateMap(memMap, allocReqs.filter(_.category == SocBusCategory.MEM).toSeq)
      allocateMap(mmioMap, allocReqs.filter(_.category == SocBusCategory.MMIO).toSeq)
    }
  }

  val logic = during build new Area {
    resolveAddresses()
    val ic = BmbInterconnectGenerator()
    ic.lock.retain()

    masterEntries.foreach { m =>
      ic.addMaster(accessRequirements = m.accessReq, bus = m.bus)
    }

    slaveEntries.foreach { s =>
      ic.addSlave(
        accessCapabilities = Handle(s.capabilities),
        accessRequirements = s.accessReq,
        bus = s.bus,
        mapping = Handle(s.mapping.get)
      )
    }

    masterEntries.foreach { m =>
      val targetSlaves = slaveEntries.filter(s => m.targets.contains(s.category)).map(_.bus).toSeq
      require(targetSlaves.nonEmpty, s"SoC BMB master with targets=${m.targets} matched no slaves")
      ic.addConnection(m.bus, targetSlaves)
    }

    pipelining(ic, masterEntries.toSeq, slaveEntries.toSeq)
    ic.lock.release()
  }
}
