package yavg.emu.core

import scala.collection.mutable
import spinal.core._
import spinal.core.sim._
import yavg.rtl.core.issue.regfile.RegfileService
import scribe._

class RegFileEmu(warpNum:Int, threadNumPerWarp:Int, registerNum:Int, dataWidth:Int) {
  val mem = Seq.fill(warpNum){
    Seq.fill(threadNumPerWarp){
      mutable.ArrayBuffer.fill[BigInt](registerNum){0}
    }
  }

  def read(warpId:Int)(threadId:Int)(addr:Int):BigInt = {
    scribe.debug(s"read regfile, warpId=${warpId}, threadId=${threadId}, addr=${addr}, value=${mem(warpId)(threadId)(addr)}")
    val value = mem(warpId)(threadId)(addr)
    assert(value >= 0 && value < (BigInt(1) << dataWidth))
    value
  }

  def write(warpId:Int)(threadId:Int)(addr:Int, value:BigInt): Unit = {
    scribe.debug(s"write regfile, warpId=${warpId}, threadId=${threadId}, addr=${addr}, value=${value}")
    assert(value < (BigInt(1) << dataWidth), s"value=${value} is out of range")
    assert(value >= 0, s"value=${value} is out of range")
    if(addr > 0) {
      mem(warpId)(threadId)(addr) = if (value < 0) value + (BigInt(1) << dataWidth) else value
    }
  }

  var hwRegfileValue: Option[Vec[Vec[Vec[Bits]]]] = None
  def setupCheck(regfileService: RegfileService): Unit = {
    hwRegfileValue = Some(regfileService.getRegfileValue.simPublic())
  }
  def check(): Unit = {
    val hwRegfileValue = this.hwRegfileValue.get
    for (warpId <- 0 until warpNum) {
      for (threadId <- 0 until threadNumPerWarp) {
        for (addr <- 0 until registerNum) {
          val hwValue = hwRegfileValue(warpId)(threadId)(addr).toBigInt
          val swValue = read(warpId)(threadId)(addr)
          if(hwValue != swValue) {
            //this.logger.error(s"check regfile value fail, warpId=${warpId}, threadId=${threadId}, addr=${addr}, hwValue=${hwValue}, swValue=${swValue}")
            simFailure(s"check regfile value fail, warpId=${warpId}, threadId=${threadId}, addr=${addr}, hwValue=${hwValue}, swValue=${swValue}")
          }
        }
      }
    }
    this.logger.info("check regfile value pass")
  }
}
