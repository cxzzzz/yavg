package yavg.tester.emulator

import scribe._
import spinal.core.ClockDomain
import spinal.core.sim._
import spinal.sim.SimThread
import yavg.isa.{Instruction, InstructionModel}
import yavg.rtl.core.fetch.MemBusIf
import yavg.tester.simulator.SimContext

import java.util.concurrent.LinkedBlockingQueue
import scala.collection.mutable

class ICacheEmu(instrWidth:Int){
  val mem = new mutable.LinkedHashMap[Long, Instruction]()

  def addInstrs(instrs:Seq[Instruction], startAddr:Long): this.type = {
    for ((instr,idx) <- instrs.zipWithIndex) {
      val addr = startAddr + idx*instrWidth/8
      mem(addr) = instr
    }
    this
  }

  def getInstr(addr:Long): Instruction = mem(addr)

  def doSim(iCacheIf:MemBusIf)(implicit cd: ClockDomain) : Seq[SimThread] = {
    val reqQueue = new LinkedBlockingQueue[Tuple2[Long, BigInt]]()

    simTime()

    val reqMonitor = fork{
      iCacheIf.req.ready #= true
      while(true){
        cd.waitSamplingWhere(iCacheIf.req.valid.toBoolean && iCacheIf.req.ready.toBoolean)
        val addr = iCacheIf.req.addr.toLong
        val tag = iCacheIf.req.tag.toBigInt
        this.logger.debug(s"recv req: addr=${addr}, tag=${tag}")
        reqQueue.put((addr, tag))
      }
    }

    val rspDriver = fork{
      iCacheIf.rsp.valid #= false
      while(true){
        if(reqQueue.size > 0){
          val (addr, tag) = reqQueue.poll()
          val rspData = mem(addr)
          this.logger.debug(s"send rsp: addr=${addr}, tag=${tag}, instr=${rspData}, instr.encode=0x${rspData.encode().toString(16)}")
          iCacheIf.rsp.valid #= true
          iCacheIf.rsp.data #= rspData.encode()
          iCacheIf.rsp.tag #= tag
          cd.waitSamplingWhere(iCacheIf.rsp.ready.toBoolean)
          iCacheIf.rsp.valid #= false
        }else{
          cd.waitSampling()
        }
      }
    }
    Seq(reqMonitor, rspDriver)
  }
}
