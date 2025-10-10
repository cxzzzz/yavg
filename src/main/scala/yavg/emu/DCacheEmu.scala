package yavg.emu

import scribe._
import spinal.core.ClockDomain
import spinal.core.sim._
import scala.collection.mutable
import spinal.core._
import spinal.sim.SimThread
import yavg.rtl.core.fetch.MemBusIf
import java.util.concurrent.LinkedBlockingQueue

class DCacheEmu {
  val mem = new mutable.LinkedHashMap[Long,Int]()

  def reset(): this.type = {
    mem.clear()
    this
  }

  val defaultValueMap: Long=>Int = _.toInt & 0xff

  def read(addr:Long , byte:Int, checkAlign:Boolean = true):BigInt = {
    if(checkAlign) assert(addr % byte == 0)
    var data: BigInt = 0
    for(i <- byte-1 to 0 by -1) {
      data = (data << 8) + mem.getOrElse[Int](addr + i, defaultValueMap(addr + i))
    }
    scribe.debug(s"read dcache: addr=0x${addr.toHexString}, byte=${byte}, data=0x${data.toString(16)}")
    data
  }

  def write(addr:Long , byte:Int, data:BigInt, strb: BigInt = -1, checkAlign:Boolean = true):Unit = {
    assert(data >= 0)
    if(checkAlign) assert(addr % byte == 0)
    scribe.debug(s"write dcache: addr=0x${addr.toHexString}, byte=${byte}, data=0x${data.toString(16)}")
    for(i <- 0 until byte){
      if(strb < 0 || ((strb >> i) & 1) != 0){
        val value = (data >> (i * 8)).toInt & 0xff
        mem(addr + i) = value
        if(addr+i==0xfe000000L){
          print(value.toChar)
        }
      }
    }
  }

  def initFromBin(binFile: String, addr:Long)={
    val bin = new java.io.FileInputStream(binFile)
    val binData = new Array[Byte](bin.available())
    bin.read(binData)
    for(i <- 0 until binData.size){
      mem(addr + i) = binData(i) & 0xff
    }
  }

  def doSim(memIf: Vec[MemBusIf])(implicit cd: ClockDomain): Seq[SimThread] = {
    val dataByte = memIf(0).req.data.getBitsWidth / 8
    (for(i <- 0 until memIf.size) yield {
      val reqQueue = new LinkedBlockingQueue[Tuple4[Long, BigInt, Boolean, BigInt]]()
      val reqMonitor = fork {
        memIf(i).req.ready #= true
        while (true) {
          cd.waitSamplingWhere(memIf(i).req.valid.toBoolean && memIf(i).req.ready.toBoolean)
          val addr = memIf(i).req.addr.toLong
          val tag = memIf(i).req.tag.toBigInt
          val write = memIf(i).req.write.toBoolean
          val data = memIf(i).req.data.toBigInt
          val strb = memIf(i).req.strb.toBigInt
          this.logger.trace(s"recv req: addr=${addr}, tag=${tag}, write=${write}, mask=0b${strb.toString(2)}, data = 0x${data.toString(16)}")
          if( write) {
            this.write(addr, dataByte, data, strb = strb)
          }else {
            reqQueue.put((addr, tag, write, data))
          }
        }
      }

      val rspDriver = fork {
        memIf(i).rsp.valid #= false
        while (true) {
          if (reqQueue.size > 0) {
            val (addr, tag, write, data) = reqQueue.poll()
            assert(write == false)
            val rspData = this.read(addr, dataByte)
            this.logger.trace(s"send rsp: addr=${addr}, tag=${tag}, data=0x${rspData.toString(16)}")
            memIf(i).rsp.valid #= true
            memIf(i).rsp.data #= rspData
            memIf(i).rsp.tag #= tag
            cd.waitSamplingWhere(memIf(i).rsp.ready.toBoolean)
            memIf(i).rsp.valid #= false
          } else {
            cd.waitSampling()
          }
        }
      }
      Seq(reqMonitor, rspDriver)
    }).flatten
  }
}
