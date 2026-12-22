package yavg.rtl.soc

import spinal.core.{Bits, Mem}
import spinal.core.fiber.{Handle, Lock}
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.SizeMapping
import yavg.YavgSocParam
import yavg.emu.ctx.mem.MmioModel

sealed trait SocBusCategory
object SocBusCategory {
  case object MEM extends SocBusCategory
  case object MMIO extends SocBusCategory
}

sealed trait SocSlaveSimBackend
object SocSlaveSimBackend {
  case class OnChipRam(ram: () => Mem[Bits]) extends SocSlaveSimBackend
  case class ExternalBmb(bus: () => Bmb) extends SocSlaveSimBackend
}

trait MmioModelProvider {
  def mmioModel: MmioModel
}

trait SocSlavePort {
  def category: SocBusCategory
  def mapping: Handle[SizeMapping]
  def bmbParam: BmbParameter
  def connect(slaveBus: Bmb): Unit
  def setSimBackend(backend: SocSlaveSimBackend): this.type
  def simBackend: Option[SocSlaveSimBackend]
}

trait SocMasterPort {
  def targets: Set[SocBusCategory]
  def bus: Handle[Bmb]
  def connect(masterBus: Bmb): Unit
}

trait SocBusService {
  def socParam: YavgSocParam
  def memMap: SizeMapping = socParam.memMap
  def mmioMap: SizeMapping = socParam.mmioMap
  def ic: BmbInterconnectGenerator
  def topologyLock: Lock
  def pipelineLock: Lock

  def masters: Seq[SocMasterPort]
  def slaves: Seq[SocSlavePort]

  def ensureAddressesResolved(): Unit

  def addMemSlave(
      size: BigInt,
      capabilities: BmbAccessCapabilities,
      priority: Int = 0,
      onMapped: SizeMapping => Unit = _ => ()
  ): SocSlavePort

  def addMmioSlave(
      size: BigInt,
      capabilities: BmbAccessCapabilities,
      priority: Int = 0
  ): SocSlavePort

  /** Reserves an aligned range in `memMap` without creating a SoC-level BMB slave. */
  def reserveMemAddress(size: BigInt, priority: Int = 0): Handle[SizeMapping]

  /** Reserves an aligned range in `mmioMap` without creating a SoC-level BMB slave. */
  def reserveMmioAddress(size: BigInt, priority: Int = 0): Handle[SizeMapping]

  def addMaster(targets: Set[SocBusCategory]): SocMasterPort
}

case class LinkerRegion(name: String, mapping: SizeMapping)

trait SocPlatformContributor {
  protected def defaultHeaderPrefix: Option[String] = None
  private var customHeaderPrefix: Option[String] = None

  def withHeaderPrefix(prefix: String): this.type = {
    require(prefix.nonEmpty, "Header prefix must be non-empty")
    customHeaderPrefix = Some(prefix)
    this
  }

  final def headerPrefix: Option[String] = customHeaderPrefix.orElse(defaultHeaderPrefix)

  protected def localHeaderDefines: Seq[(String, BigInt)] = Nil
  protected def localLinkerRegions: Seq[LinkerRegion] = Nil
  def linkerSymbols: Seq[(String, BigInt)] = Nil

  final def headerDefines: Seq[(String, BigInt)] =
    localHeaderDefines.map { case (k, v) => headerPrefix.fold(k)(p => s"${p}_$k") -> v }

  final def linkerRegions: Seq[LinkerRegion] =
    localLinkerRegions.map { r => r.copy(name = headerPrefix.fold(r.name)(p => s"${p}_${r.name}")) }
}
