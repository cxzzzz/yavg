package yavg.test.runner

import spinal.core.{ClockDomain, Component}
import spinal.core.{Bits, Mem}
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.YavgSoc
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

import scala.collection.mutable

/** Per-simulation handle for driving a specific DUT instance. */
trait TargetHandle {
  /** Start clocks/reset and bring target interfaces to a clean idle state. */
  def reset(): Unit

  /** Attach bus/peripheral responders and load program code/data into target memory. */
  def load(program: Program): Unit

  /** Trigger kernel execution starting at `startupPC`. */
  def start(startupPC: Long): Unit
}

/** Describes how to elaborate-patch, inspect, and drive a hardware DUT in simulation. */
trait SimTarget[T <: Component] {
  def coresOf(dut: T): Seq[YavgCore]
  def clockDomainOf(dut: T): ClockDomain = dut.clockDomain
  def clockPeriod: Long
  def tailCycles: Int = 2000
  def patchDut(dut: T): Unit = {}
  def open(dut: T): TargetHandle
}

/** Shared helper for 0-cycle simulation backdoor preload of YavgSoc on-chip RAMs. */
object SocBackdoorLoader {
  def patch(soc: YavgSoc): Unit = {
    soc.rom.ram.simPublic()
    soc.globalMem.ram.simPublic()
    soc.localMem.ram.simPublic()
  }

  def load(soc: YavgSoc, program: Program): Unit = {
    val tp = soc.tp
    val regions = Seq(
      (tp.romMemMap, soc.rom.ram),
      (tp.globalMemMap, soc.globalMem.ram),
      (tp.localMemMap, soc.localMem.ram),
    )

    // Cache modified beats in Scala so consecutive sub-beat writes (e.g. 4B instructions into 256b RAM)
    // do not read stale pre-delta values from Verilator via ram.getBigInt.
    val beatCache = mutable.HashMap[(Mem[Bits], Int), BigInt]()

    def writeBytes(startAddr: Long, bytes: Array[Byte]): Unit = {
      var i = 0
      while (i < bytes.length) {
        val curAddr = startAddr + i
        val (mapping, ram) = regions.find(_._1.hit(curAddr)).getOrElse(
          throw new IllegalArgumentException(
            s"Address 0x${curAddr.toHexString} is outside preloaded SoC RAM regions"
          )
        )
        val beatBytes = ram.width / 8
        val offset = BigInt(curAddr) - mapping.base
        val beatIndex = (offset / beatBytes).toInt
        val byteInBeat = (offset % beatBytes).toInt
        val chunkLen = math.min(beatBytes - byteInBeat, bytes.length - i)
        var beat = beatCache.getOrElse(
          (ram, beatIndex),
          if (chunkLen == beatBytes) BigInt(0) else ram.getBigInt(beatIndex)
        )
        for (b <- 0 until chunkLen) {
          val shift = (byteInBeat + b) * 8
          beat = (beat & ~(BigInt(0xff) << shift)) | (BigInt(bytes(i + b) & 0xff) << shift)
        }
        beatCache((ram, beatIndex)) = beat
        i += chunkLen
      }
    }

    program.data.foreach { case (addr, data) =>
      writeBytes(addr, data)
    }

    program.code.foreach { case (addr, instrs) =>
      var curAddr = addr
      instrs.foreach { instr =>
        assert((curAddr & 3L) == 0, s"Unaligned instruction address: 0x${curAddr.toHexString}")
        val word = (instr.encode() & 0xffffffffL).toInt
        writeBytes(
          curAddr,
          Array(
            (word & 0xff).toByte,
            ((word >>> 8) & 0xff).toByte,
            ((word >>> 16) & 0xff).toByte,
            ((word >>> 24) & 0xff).toByte
          )
        )
        curAddr += 4
      }
    }

    beatCache.foreach { case ((ram, beatIndex), beat) =>
      ram.setBigInt(beatIndex, beat)
    }
  }
}

/** Shared helper for populating a standalone software MemPlugin with raw program bytes. */
private[runner] object RawMemLoader {
  def load(mem: MemPlugin, program: Program): Unit = {
    program.code.foreach { case (addr, instrs) =>
      var curAddr = addr
      instrs.foreach { instr =>
        mem.write(curAddr, byte = 4, data = instr.encode())
        curAddr += 4
      }
    }
    program.data.foreach { case (addr, data) =>
      mem.write(addr, data)
    }
  }
}
