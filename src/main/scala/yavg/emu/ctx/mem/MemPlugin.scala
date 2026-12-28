package yavg.emu.ctx.mem

import scala.collection.mutable

import scribe._
import spinal.core.assert
import spinal.lib.bus.misc.SizeMapping
import yavg.emu.ctx.StatefulContextPlugin
import yavg.isa.Instruction

abstract class MmioModel(val sizeMapping: SizeMapping) {
  def hit(addr: Long): Boolean = sizeMapping.hit(addr)
  def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt
  def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit
  def reset(): Unit = {}
}

class UartModel(sizeMapping: SizeMapping) extends MmioModel(sizeMapping) {
  override def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt = {
    assert(byte == 4)
    assert(addr % 4 == 0)
    val offset = (addr - sizeMapping.base).toInt
    offset match {
      case 4 => 32 << 16 // bits[23:16] = txFifoAvailable (matches SpinalHDL BmbUartCtrl)
      case 8 => 0
      case _ => 0
    }
  }

  override def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit = {
    assert(byte == 4)
    assert(strb == 0xf || strb == -1)
    assert(addr % 4 == 0)
    val offset = (addr - sizeMapping.base).toInt
    offset match {
      case 0 => print((data & 0xff).toChar)
      case _ =>
    }
  }
}

class MemPlugin(mmioModels: Seq[MmioModel] = Nil) extends StatefulContextPlugin {

  val mem = new mutable.LinkedHashMap[Long, Int]()
  val supportedInstrs = new mutable.LinkedHashSet[Instruction]()

  private def findMmio(addr: Long): Option[MmioModel] = {
    if (mmioModels.isEmpty) None
    else {
      val hits = mmioModels.filter(_.hit(addr))
      assert(hits.size <= 1, s"multiple MMIO models hit addr 0x${addr.toHexString}")
      hits.headOption
    }
  }

  def reset(): Unit = {
    mem.clear()
    supportedInstrs.clear()
    mmioModels.foreach(_.reset())
  }

  def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt = {
    findMmio(addr) match {
      case Some(model) => model.read(addr, byte, checkAlign)
      case None =>
        if (checkAlign) assert(byte == 0 || addr % byte == 0)
        var data: BigInt = 0
        for (i <- byte - 1 to 0 by -1) {
          data = (data << 8) + mem.getOrElse[Int](addr + i, 0)
        }
        this.logger.trace(s"read dcache: addr=0x${addr.toHexString}, byte=$byte, data=0x${data.toString(16)}")
        data
    }
  }

  def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit = {
    findMmio(addr) match {
      case Some(model) => model.write(addr, byte, data, strb, checkAlign)
      case None =>
        assert(data >= 0)
        if (checkAlign) assert(addr % byte == 0)
        this.logger.trace(s"write dcache: addr=0x${addr.toHexString}, byte=$byte, data=0x${data.toString(16)}")
        for (i <- 0 until byte) {
          if (strb < 0 || ((strb >> i) & 1) != 0) {
            val value = (data >> (i * 8)).toInt & 0xff
            mem(addr + i) = value
          }
        }
    }
  }

  def write(addr: Long, data: Array[Byte]): Unit = {
    for (i <- data.indices) {
      write(addr + i, byte = 1, data = data(i) & 0xff)
    }
  }

  def writeInstr(addr: Long, instr: Instruction): Unit = {
    assert(findMmio(addr).isEmpty, s"MMIO model hit addr 0x${addr.toHexString} when writing instruction")
    assert(supportedInstrs.contains(instr), s"instruction $instr is not supported")
    write(addr, byte = instr.width / 8, data = instr.encode())
  }

  def writeInstrs(addr: Long, instrs: scala.collection.Seq[Instruction]): Unit = {
    var curAddr = addr
    for (instr <- instrs) {
      writeInstr(curAddr, instr)
      curAddr += instr.width / 8
    }
  }

  def addSupportedInstrs(instrs: scala.collection.Seq[Instruction]): Unit = {
    supportedInstrs ++= instrs
  }

  def readInstr(addr: Long): Instruction = {
    assert(findMmio(addr).isEmpty, s"MMIO model hit addr 0x${addr.toHexString} when reading instruction")
    val encodedInstr = read(addr, byte = supportedInstrs.head.width / 8, checkAlign = true)
    val instrs = (for (instr <- supportedInstrs) yield {
      assert(instr.width % 8 == 0)
      instr.decode(encodedInstr)
    }).filter(_.nonEmpty)
    if (instrs.size == 1) instrs.head.get
    else if (instrs.isEmpty) {
      throw new IllegalArgumentException(
        s"No instruction decodes at addr 0x${addr.toHexString}, encoded=0x${encodedInstr.toString(16)}, supportedInstrs=${supportedInstrs.map(_.getClass.getSimpleName).take(5).mkString(",")}..."
      )
    } else {
      throw new IllegalArgumentException(
        s"multiple instructions found at addr 0x${addr.toHexString}: ${instrs.mkString(", ")}"
      )
    }
  }
}
