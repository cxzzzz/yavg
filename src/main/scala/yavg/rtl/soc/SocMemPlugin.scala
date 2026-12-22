package yavg.rtl.soc

import scala.collection.mutable.ArrayBuffer

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.SizeMapping
import yavg.rtl.lib.plugin.FiberPlugin

abstract class SocMemPlugin(
    val size: BigInt,
    val dataWidth: Int,
    val addrPriority: Int = 0
) extends FiberPlugin with SocPlatformContributor {

  require(
    size > 0 && size % (dataWidth / 8) == 0,
    s"Memory size ($size) must be positive and a multiple of bus word size (${dataWidth / 8})"
  )

  override def isolateComponent: Boolean = false

  private case class SubSlice(
      regionName: String,
      offset: BigInt,
      size: BigInt,
      mapping: Handle[SizeMapping]
  )

  private val slices = ArrayBuffer[SubSlice]()
  private var cursor: BigInt = 0
  private var finalized = false

  private def alignUp(v: BigInt, alignment: BigInt): BigInt = {
    val rem = v % alignment
    if (rem == 0) v else v + (alignment - rem)
  }

  /** Allocates the remaining physical capacity of this memory as a single logical region. */
  def allocate(regionName: String): Handle[SizeMapping] =
    allocate(regionName, size - cursor)

  /** Carves a naturally-aligned logical region out of `[0, size)` without altering hardware capacity. */
  def allocate(regionName: String, regionSize: BigInt): Handle[SizeMapping] = {
    require(!finalized, s"Cannot allocate region after setup starts on ${this.getName()}")
    require(regionName.nonEmpty, "Linker region name must be non-empty")
    val wordBytes = dataWidth / 8
    require(
      regionSize > 0 && regionSize % wordBytes == 0,
      s"Memory region '$regionName' size ($regionSize) must be positive and a multiple of word size ($wordBytes)"
    )
    val alignedSpan = BigInt(1) << log2Up(regionSize)
    val offset = alignUp(cursor, alignedSpan)
    require(
      offset + regionSize <= size,
      s"Memory region '$regionName' (offset=$offset, size=$regionSize) exceeds physical memory size ($size)"
    )
    cursor = offset + regionSize
    val h = Handle[SizeMapping]
    slices += SubSlice(regionName, offset, regionSize, h)
    h
  }

  protected def busCapabilities: BmbAccessCapabilities

  protected val port: Handle[SocSlavePort] = during setup {
    finalized = true
    val bus = host[SocBusService]
    slices.foreach(s => bus.registerRegion(s.regionName, s.mapping))
    bus.addMemSlave(
      size = size,
      capabilities = busCapabilities,
      priority = addrPriority,
      onMapped = sm =>
        slices.foreach { s =>
          s.mapping.load(SizeMapping(sm.base + s.offset, s.size))
        }
    )
  }

  override protected def localLinkerRegions: Seq[LinkerRegion] =
    slices.map(s => LinkerRegion(s.regionName, s.mapping.get)).toSeq
}

class OnChipRamPlugin(
    size: BigInt,
    dataWidth: Int,
    addrPriority: Int = 0
) extends SocMemPlugin(size, dataWidth, addrPriority) {

  def this(
      regionName: String,
      size: BigInt,
      dataWidth: Int,
      addrPriority: Int
  ) = {
    this(size, dataWidth, addrPriority)
    allocate(regionName)
  }

  def this(
      regionName: String,
      size: BigInt,
      dataWidth: Int
  ) = this(regionName, size, dataWidth, 0)

  override protected def busCapabilities: BmbAccessCapabilities =
    BmbOnChipRam.busCapabilities(size, dataWidth)

  val logic = during build new Area {
    val p = port.get
    val ram = BmbOnChipRam(p = p.bmbParam, size = size)
    p.connect(ram.io.bus)
    p.setSimBackend(SocSlaveSimBackend.OnChipRam(() => ram.ram))
  }
}

class BmbMemPortPlugin(
    size: BigInt,
    dataWidth: Int,
    addrPriority: Int = 0
) extends SocMemPlugin(size, dataWidth, addrPriority) {

  def this(
      regionName: String,
      size: BigInt,
      dataWidth: Int,
      addrPriority: Int
  ) = {
    this(size, dataWidth, addrPriority)
    allocate(regionName)
  }

  def this(
      regionName: String,
      size: BigInt,
      dataWidth: Int
  ) = this(regionName, size, dataWidth, 0)

  override protected def busCapabilities: BmbAccessCapabilities =
    BmbAccessCapabilities(
      addressWidth = log2Up(size),
      dataWidth = dataWidth,
      alignment = BmbParameter.BurstAlignement.WORD
    )

  val logic = during build new Area {
    val p = port.get
    val extBus = host.rework {
      master(Bmb(p.bmbParam)).setCompositeName(BmbMemPortPlugin.this, "bus", weak = true)
    }
    p.connect(extBus)
    p.setSimBackend(SocSlaveSimBackend.ExternalBmb(() => extBus))
  }
}
