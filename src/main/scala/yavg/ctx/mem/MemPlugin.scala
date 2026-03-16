package yavg.ctx.mem

import scribe.AnyLogging
import spinal.core.assert
import spinal.lib.bus.misc.SizeMapping
import yavg.ctx.StatefulContextPlugin
import yavg.isa.Instruction

import scala.collection.mutable

class MemPlugin extends StatefulContextPlugin {

  val mem = new mutable.LinkedHashMap[Long,Int]()
  val supportedInstrs = new mutable.LinkedHashSet[Instruction]()
  var defaultInstr:Option[Instruction] = None

  def reset(): Unit = {
    mem.clear()
    supportedInstrs.clear()
  }

  def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt = {
    if(checkAlign) assert(byte == 0 || addr % byte == 0)
    var data: BigInt = 0
    for(i <- byte-1 to 0 by -1) {
      data = (data << 8) + mem.getOrElse[Int](addr + i, 0)
    }
    this.logger.trace(s"read dcache: addr=0x${addr.toHexString}, byte=${byte}, data=0x${data.toString(16)}")
    data
  }

  def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit = {
    assert(data >= 0)
    if(checkAlign) assert(addr % byte == 0)
    this.logger.trace(s"write dcache: addr=0x${addr.toHexString}, byte=${byte}, data=0x${data.toString(16)}")
    for(i <- 0 until byte){
      if(strb < 0 || ((strb >> i) & 1) != 0){
        val value = (data >> (i * 8)).toInt & 0xff
        mem(addr + i) = value

        // io
        if(addr+i==0xfe000000L){
          print(value.toChar)
        }
      }
    }
  }

  def write(addr:Long, data:Array[Byte]): Unit = {
    for(i <- 0 until data.size){
      write(addr + i, byte = 1, data = data(i) & 0xff)
    }
  }

  def writeInstr(addr: Long, instr: Instruction): Unit = {
    assert(supportedInstrs.contains(instr), s"instruction $instr is not supported")
    write(addr, byte = instr.width/8, data = instr.encode())
  }

  def writeInstrs(addr: Long, instrs: scala.collection.Seq[Instruction]): Unit = {
    var curAddr = addr
    for(instr <- instrs){
      writeInstr(curAddr, instr)
      curAddr += instr.width/8
    }
  }

  def addSupportedInstrs(instrs: scala.collection.Seq[Instruction]): Unit = {
    supportedInstrs ++= instrs
  }

  def readInstr(addr: Long): Instruction = {
    if (supportedInstrs.isEmpty) {
      throw new IllegalStateException(s"No supported instructions registered when reading at addr 0x${addr.toHexString}")
    }
    val encodedInstr = read(addr, byte = supportedInstrs.head.width/8, checkAlign = true)
    val instrs = (for( instr <- supportedInstrs) yield {
      assert(instr.width % 8 == 0)
      instr.decode(encodedInstr)
    }).filter(_.nonEmpty)
    if(instrs.size == 1) instrs.head.get
    else if(instrs.size == 0) {
      throw new IllegalArgumentException(s"No instruction decodes at addr 0x${addr.toHexString}, encoded=0x${encodedInstr.toString(16)}, supportedInstrs=${supportedInstrs.map(_.getClass.getSimpleName).take(5).mkString(",")}...")
    }
    else throw new IllegalArgumentException(s"multiple instructions found at addr 0x${addr.toHexString}: ${instrs.mkString(", ")}")
  }

  def setDefaultInstr(instr: Instruction): Unit = {
    defaultInstr = Some(instr)
  }
}

class MemWithPeripheralPlugin(peripherals: Seq[Peripheral]) extends MemPlugin{
  override def reset(): Unit = {
    super.reset()
    peripherals.foreach(_.reset())
  }

  override def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt = {
    if(peripherals.exists(_.hit(addr))) {
      assert(peripherals.count(_.hit(addr)) == 1, s"multiple peripherals hit addr 0x${addr.toHexString}")
      peripherals.find(_.hit(addr)).get.read(addr, byte, checkAlign)
    } else {
      super.read(addr, byte, checkAlign)
    }
  }

  override def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit = {
    if(peripherals.exists(_.hit(addr))) {
      assert(peripherals.count(_.hit(addr)) == 1, s"multiple peripherals hit addr 0x${addr.toHexString}")
      peripherals.find(_.hit(addr)).get.write(addr, byte, data, strb, checkAlign)
    } else {
      super.write(addr, byte, data, strb, checkAlign)
    }
  }

  override def writeInstr(addr: Long, instr: Instruction): Unit = {
    assert(!peripherals.exists(_.hit(addr)), s"peripheral hit addr 0x${addr.toHexString} when writing instruction")
    super.writeInstr(addr, instr)
  }

  override def readInstr(addr: Long): Instruction = {
    assert(!peripherals.exists(_.hit(addr)), s"peripheral hit addr 0x${addr.toHexString} when reading instruction")
    super.readInstr(addr)
  }
}

abstract class Peripheral(sizeMapping: SizeMapping) {
  def hit(addr: Long): Boolean = sizeMapping.hit(addr)
  def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt
  def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit
  def reset(): Unit
}

class Uart(sizeMapping: SizeMapping) extends Peripheral(sizeMapping) {
  override def read(addr: Long, byte: Int, checkAlign: Boolean = true): BigInt = {
    assert(byte == 4)
    assert(addr % 4 == 0)
    (addr - sizeMapping.base).toInt match {
      case 4 => 1 // uart write fifo available
    }
  }
  override def write(addr: Long, byte: Int, data: BigInt, strb: BigInt = -1, checkAlign: Boolean = true): Unit = {
    assert(byte == 4)
    assert(strb == 0xf || strb == -1)
    assert(addr % 4 == 0)
    (addr - sizeMapping.base).toInt match {
      case 0 => print((data & 0xff).toChar) // write data to uart
    }
  }
  override def reset(): Unit = {}
}
