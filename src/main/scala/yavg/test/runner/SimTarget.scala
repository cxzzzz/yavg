package yavg.test.runner

import spinal.core.{ClockDomain, Component}
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.YavgSoc
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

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

    def writeWord(wordAddr: Long, mask: Int, data: Int): Unit = {
      val (mapping, ram) = regions.find(_._1.hit(wordAddr)).getOrElse(
        throw new IllegalArgumentException(
          s"Address 0x${wordAddr.toHexString} is outside preloaded SoC RAM regions"
        )
      )
      val wordIndex = ((BigInt(wordAddr) - mapping.base) >> 2).toInt
      val merged = if (mask == 0xf) {
        data
      } else {
        var acc = ram.getBigInt(wordIndex).toInt
        for (b <- 0 until 4) {
          if (((mask >> b) & 1) != 0) {
            val shift = b * 8
            acc = (acc & ~(0xff << shift)) | (data & (0xff << shift))
          }
        }
        acc
      }
      ram.setBigInt(wordIndex, BigInt(merged & 0xffffffffL))
    }

    program.data.foreach { case (addr, data) =>
      var i = 0
      while (i < data.length) {
        val curAddr = addr + i
        val wordAddr = curAddr & ~3L
        val byteOffset = (curAddr & 3L).toInt
        val chunkLen = math.min(4 - byteOffset, data.length - i)
        var mask = 0
        var wordData = 0
        for (b <- 0 until chunkLen) {
          mask |= 1 << (byteOffset + b)
          wordData |= (data(i + b) & 0xff) << ((byteOffset + b) * 8)
        }
        writeWord(wordAddr, mask, wordData)
        i += chunkLen
      }
    }

    program.code.foreach { case (addr, instrs) =>
      var curAddr = addr
      instrs.foreach { instr =>
        assert(instr.width == 32)
        assert((curAddr & 3L) == 0, s"Unaligned instruction address: 0x${curAddr.toHexString}")
        writeWord(curAddr, 0xf, (instr.encode() & 0xffffffffL).toInt)
        curAddr += 4
      }
    }
  }
}

/** Shared helper for populating a standalone software MemPlugin with raw program bytes. */
private[runner] object RawMemLoader {
  def load(mem: MemPlugin, program: Program): Unit = {
    program.code.foreach { case (addr, instrs) =>
      var curAddr = addr
      instrs.foreach { instr =>
        assert(instr.width == 32)
        mem.write(curAddr, byte = 4, data = instr.encode())
        curAddr += 4
      }
    }
    program.data.foreach { case (addr, data) =>
      mem.write(addr, data)
    }
  }
}
