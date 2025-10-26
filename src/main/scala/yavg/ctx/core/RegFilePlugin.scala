package yavg.ctx.core

import spinal.core.sim._
import spinal.core.{Bits, Vec, assert}
import yavg.ctx.StatefulContextPlugin
import yavg.rtl.core.issue.regfile.RegfileService
import scribe._

import scala.collection.mutable

class RegFilePlugin(warpNum:Int, threadNumPerWarp:Int, registerNum:Int, dataWidth:Int) extends StatefulContextPlugin{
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

  def write(warpId:Int)(threadId:Int)(addr:Int, value:BigInt): Unit = {
    scribe.debug(s"write regfile, warpId=${warpId}, threadId=${threadId}, addr=${addr}, value=${value}")
    assert(value < (BigInt(1) << dataWidth), s"value=${value} is out of range")
    assert(value >= 0, s"value=${value} is out of range")
    if(addr > 0) {
      mem(warpId)(threadId)(addr) = if (value < 0) value + (BigInt(1) << dataWidth) else value
    }
  }
}
