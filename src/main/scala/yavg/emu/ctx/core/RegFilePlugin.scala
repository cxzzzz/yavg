package yavg.emu.ctx.core
import yavg.emu.ctx.StatefulContextPlugin

import spinal.core.sim._
import spinal.core.{Bits, Vec, assert}

import yavg.rtl.core.issue.regfile.RegfileService
import scribe._
import yavg.test.trace.{RegFileEvent, Trace}

import scala.collection.mutable

trait RegFileService extends StatefulContextPlugin {
  def read(warpId:Int)(threadId:Int)(addr:Int):BigInt
  def write(warpId:Int)(threadId:Int)(addr:Int, value:BigInt, strb:BigInt = -1): Unit
}

class RegFilePlugin(warpNum:Int, threadNumPerWarp:Int, registerNum:Int, dataWidth:Int) extends RegFileService {
  assert(dataWidth % 8 == 0)
  val dataByte = dataWidth / 8

  val mem = Seq.fill(warpNum){
    Seq.fill(threadNumPerWarp){
      mutable.ArrayBuffer.fill[BigInt](registerNum){0}
    }
  }

  override def reset(): Unit = {
    for (warpId <- 0 until warpNum; threadId <- 0 until threadNumPerWarp; addr <- 0 until registerNum) {
          write(warpId)(threadId)(addr, 0)
    }
  }

  def read(warpId:Int)(threadId:Int)(addr:Int):BigInt = {
    scribe.debug(s"read regfile, warpId=${warpId}, threadId=${threadId}, addr=${addr}, value=${mem(warpId)(threadId)(addr)}")
    val value = mem(warpId)(threadId)(addr)
    assert(value >= 0 && value < (BigInt(1) << dataWidth))
    value
  }

  def write(warpId:Int)(threadId:Int)(addr:Int, value:BigInt, strb: BigInt = -1): Unit = {
    val realStrb = if(strb == -1) (BigInt(1) << dataByte) - 1 else strb
    assert(realStrb == (BigInt(1) << dataByte) - 1 , s"strb=${strb} is not supported")
    this.logger.trace(s"write regfile, warpId=${warpId}, threadId=${threadId}, addr=${addr}, value=${value}")
    assert(value < (BigInt(1) << dataWidth), s"value=${value} is out of range")
    assert(value >= 0, s"value=${value} is out of range")
    if(addr > 0) {
      mem(warpId)(threadId)(addr) = if (value < 0) value + (BigInt(1) << dataWidth) else value
    }
  }
}

class RegFileTracePlugin(warpNum:Int, threadNumPerWarp:Int, registerNum:Int, dataWidth:Int) extends RegFileService with Trace[RegFileEvent]{
  assert(dataWidth % 8 == 0)
  val dataByte = dataWidth / 8

  lazy val regfile = host.list[RegFileService].filter(_.priority < this.priority).sortBy(_.priority).last
  lazy val sch = host[SchedulePlugin]

  override def read(warpId:Int)(threadId:Int)(addr:Int):BigInt = {
    regfile.read(warpId)(threadId)(addr)
  }

  override def write(warpId: Int)(threadId: Int)(addr: Int, value: BigInt, strb: BigInt = -1): Unit = {
    regfile.write(warpId)(threadId)(addr, value, strb)
    if (addr != 0) {
      val pc = sch.warpPCs(warpId).get
      val realStrb = if(strb == -1) (BigInt(1) << dataByte) - 1 else strb
      add(RegFileEvent(warpId * threadNumPerWarp + threadId, pc, write = true, addr = addr, data = value, strb = realStrb))
    }
  }

  override def reset(): Unit = {
    super[Trace].reset()
  }
}
