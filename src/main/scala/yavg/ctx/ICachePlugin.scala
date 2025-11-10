package yavg.ctx

import scribe._
import spinal.core.ClockDomain
import spinal.core.sim._
import spinal.sim.SimThread
import yavg.isa.{Instruction, InstructionModel}
import yavg.rtl.core.fetch.MemBusIf

import java.util.concurrent.LinkedBlockingQueue
import scala.collection.mutable
import scala.collection.Seq

class ICachePlugin(instrWidth:Int) extends StatefulContextPlugin {
  val mem = new mutable.LinkedHashMap[Long, Instruction]()
  var addr = 0L

  def addInstrs(instrs:Seq[Instruction], startAddr:Long = -1): this.type = {
    val _startAddr = if(startAddr < 0) addr else startAddr
    for ((instr,idx) <- instrs.zipWithIndex) {
      val addr = _startAddr + idx*instrWidth/8
      mem(addr) = instr
    }
    this.addr = _startAddr + instrs.size*instrWidth/8
    this
  }

  def getInstr(addr:Long): Instruction = {
    val instr = if (mem.contains(addr) || defaultInstr.isEmpty) mem(addr) else defaultInstr.get
    this.logger.trace(s"get instr at addr=0x${addr.toHexString}, instr=${instr}")
    instr
  }

  private var defaultInstr:Option[Instruction] = None
  def setDefaultInstr(instr:Instruction): this.type = {
    defaultInstr = Some(instr)
    this
  }

  def reset(): Unit = {
    mem.clear()
    defaultInstr = None
    addr = 0
  }

  def addEncodedInstrs(data:Array[Byte], addr:Long, suppoortedInstrs:Seq[Instruction]) = {
    var curAddr: Long = addr
    for(i <- 0 until data.length/instrWidth/8) {
      var encodedInstr = BigInt(0)
      for(j <- 0 until instrWidth/8) {
        encodedInstr = encodedInstr | (BigInt(data(i*instrWidth/8+j) & 0xff) << (j * 8))
      }
      val instrs = suppoortedInstrs.map(_.decode(encodedInstr)).filter(_.nonEmpty)
      instrs.size match {
        case 0 =>
          this.logger.warn(s"can not decode instr at addr=0x${curAddr.toHexString}, value=0x${encodedInstr.toString(16)}")
        case 1 => {
          this.logger.trace(s"decode instr at addr=0x${curAddr.toHexString}, instr=${instrs.head.get}")
          addInstrs(Seq(instrs.head.get), curAddr)
        }
        case _ => throw new Exception(s"ICacheEmu: multiple instr decoded at addr=0x${curAddr.toHexString}")
      }
      curAddr = curAddr + instrWidth/8
    }
  }

}
