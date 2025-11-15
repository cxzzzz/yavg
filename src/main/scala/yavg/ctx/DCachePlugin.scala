package yavg.ctx

import scribe._
import spinal.core.{ClockDomain, Vec, assert}
import spinal.core.sim.fork
import spinal.sim.SimThread
import yavg.rtl.core.fetch.MemBusIf

import java.util.concurrent.LinkedBlockingQueue
import scala.collection.mutable

class DCachePlugin extends StatefulContextPlugin {
  val mem = new mutable.LinkedHashMap[Long,Int]()

  def reset(): Unit = mem.clear()

  val defaultValueMap: Long=>Int = _.toInt & 0xff

  def read(addr:Long , byte:Int, checkAlign:Boolean = true):BigInt = {
    if(checkAlign) assert(byte == 0 || addr % byte == 0)
    var data: BigInt = 0
    for(i <- byte-1 to 0 by -1) {
      data = (data << 8) + mem.getOrElse[Int](addr + i, defaultValueMap(addr + i))
    }
    this.logger.trace(s"read dcache: addr=0x${addr.toHexString}, byte=${byte}, data=0x${data.toString(16)}")
    data
  }

  def write(addr:Long , byte:Int, data:BigInt, strb: BigInt = -1, checkAlign:Boolean = true):Unit = {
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
}
