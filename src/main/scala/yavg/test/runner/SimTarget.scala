package yavg.test.runner

import scala.collection.mutable

import spinal.core.{Bits, ClockDomain, Component, HertzNumber, Mem}
import spinal.core.sim._
import spinal.lib.bus.misc.SizeMapping
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.{MemPlugin, MmioModel}
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.soc.{SocBusService, SocPlatformConfig, SocSlavePort, SocSlaveSimBackend, YavgSoc}
import yavg.test.cases.Program

trait TargetHandle {
  def reset(): Unit
  def load(program: Program): Unit
  def start(startupPC: Long): Unit
}

trait SimTarget[T <: Component] {
  def coresOf(dut: T): Seq[YavgCore]
  def clockDomainOf(dut: T): ClockDomain = dut.clockDomain
  def clockPeriod: Long
  def clockFrequency: Option[HertzNumber] = None
  def tailCycles: Int = 2000
  def patchDut(dut: T): Unit = {}
  def platformConfigOf(dut: T): SocPlatformConfig
  def mmioModelsOf(dut: T): Seq[MmioModel] = Seq.empty
  def createEmulator(dut: T): CoreEmulator = {
    val cores = coresOf(dut)
    require(cores.size == 1, s"CoreEmulator expects 1 core, got ${cores.size}")
    new CoreEmulator(new YavgCoreContext(cores.head.cp, mmioModelsOf(dut)))
  }
  def open(dut: T): TargetHandle
}

object SocSimLoader {
  // Batch sub-beat writes in Scala so consecutive writes into the same wide RAM beat
  // do not read stale pre-delta values from Verilator via `ram.getBigInt`.
  private def preloadRam(ram: Mem[Bits], segments: Seq[(Long, Array[Byte])]): Unit = {
    val beatBytes = ram.width / 8
    val beatCache = mutable.HashMap[Int, BigInt]()

    segments.foreach { case (localOffset, bytes) =>
      var i = 0
      while (i < bytes.length) {
        val curOffset = localOffset + i
        val beatIndex = (curOffset / beatBytes).toInt
        val byteInBeat = (curOffset % beatBytes).toInt
        val chunkLen = (beatBytes - byteInBeat) min (bytes.length - i)
        var beat = beatCache.getOrElse(
          beatIndex,
          if (chunkLen == beatBytes) BigInt(0) else ram.getBigInt(beatIndex)
        )
        for (b <- 0 until chunkLen) {
          val shift = (byteInBeat + b) * 8
          beat = (beat & ~(BigInt(0xff) << shift)) | (BigInt(bytes(i + b) & 0xff) << shift)
        }
        beatCache(beatIndex) = beat
        i += chunkLen
      }
    }

    beatCache.foreach { case (beatIndex, beat) =>
      ram.setBigInt(beatIndex, beat)
    }
  }

  def patch(soc: YavgSoc): Unit = {
    soc.host[SocBusService].slaves.foreach { slave =>
      slave.simBackend.foreach {
        case SocSlaveSimBackend.OnChipRam(ramFn) => ramFn().simPublic()
        case SocSlaveSimBackend.ExternalBmb(_)   =>
      }
    }
  }

  def attachExternalMemories(
      soc: YavgSoc,
      cd: ClockDomain,
      timingFactory: () => BmbSimResponder.Timing = () => BmbSimResponder.Timing.Ideal
  ): Map[SocSlavePort, MemPlugin] = {
    val attached = mutable.LinkedHashMap[SocSlavePort, MemPlugin]()
    soc.host[SocBusService].slaves.foreach { slave =>
      slave.simBackend.foreach {
        case SocSlaveSimBackend.ExternalBmb(busFn) =>
          val mem = new MemPlugin()
          BmbSimResponder.attach(
            bus = busFn(),
            cd = cd,
            readBeat = (addr, bytes) => mem.read(addr, bytes),
            writeBeat = (addr, bytes, data, mask) => mem.write(addr, bytes, data, strb = mask),
            timing = timingFactory()
          )
          attached(slave) = mem
        case SocSlaveSimBackend.OnChipRam(_) =>
      }
    }
    attached.toMap
  }

  def preload(
      soc: YavgSoc,
      program: Program,
      externalMems: Map[SocSlavePort, MemPlugin] = Map.empty
  ): Unit = {
    val loadableSlaves: Seq[(SizeMapping, SocSlavePort)] =
      soc.host[SocBusService].slaves.flatMap { slave =>
        slave.simBackend.map(_ => slave.mapping.get -> slave)
      }

    val perSlaveSegments = mutable.LinkedHashMap[SocSlavePort, mutable.ArrayBuffer[(Long, Array[Byte])]]()

    def dispatchBytes(startAddr: Long, bytes: Array[Byte]): Unit = {
      var offset = 0
      while (offset < bytes.length) {
        val curAddr = BigInt(startAddr + offset)
        val (mapping, slave) = loadableSlaves
          .find(_._1.hit(curAddr))
          .getOrElse(
            throw new IllegalArgumentException(
              s"Address 0x${curAddr.toString(16)} is outside all preloadable SoC memory slaves"
            )
          )
        val chunkLen = ((mapping.highestBound - curAddr + 1) min BigInt(bytes.length - offset)).toInt
        val slice =
          if (offset == 0 && chunkLen == bytes.length) bytes
          else java.util.Arrays.copyOfRange(bytes, offset, offset + chunkLen)
        val localOffset = (curAddr - mapping.base).toLong
        perSlaveSegments
          .getOrElseUpdate(slave, mutable.ArrayBuffer[(Long, Array[Byte])]()) += (localOffset -> slice)
        offset += chunkLen
      }
    }

    program.byteSegments.foreach { case (addr, bytes) =>
      if (bytes.nonEmpty) dispatchBytes(addr, bytes)
    }

    perSlaveSegments.foreach { case (slave, segments) =>
      slave.simBackend.get match {
        case SocSlaveSimBackend.OnChipRam(ramFn) =>
          preloadRam(ramFn(), segments.toSeq)
        case SocSlaveSimBackend.ExternalBmb(_) =>
          val mem = externalMems.getOrElse(
            slave,
            throw new IllegalStateException(
              s"ExternalBmb slave at ${slave.mapping.get} was not attached before preload"
            )
          )
          segments.foreach { case (localOffset, bytes) =>
            mem.write(localOffset, bytes)
          }
      }
    }
  }
}

private[runner] object RawMemLoader {
  def load(mem: MemPlugin, program: Program): Unit = {
    program.byteSegments.foreach { case (addr, bytes) =>
      mem.write(addr, bytes)
    }
  }
}
