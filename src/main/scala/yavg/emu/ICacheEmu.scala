package yavg.emu

import scribe._
import spinal.core.ClockDomain
import spinal.core.sim._
import spinal.sim.SimThread
import yavg.isa.{Instruction, InstructionModel}
import yavg.rtl.core.fetch.MemBusIf
import yavg.sim.SimContext

import java.util.concurrent.LinkedBlockingQueue
import scala.collection.mutable

class ICacheEmu(instrWidth:Int){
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


  var defaultInstr:Option[Instruction] = None
  def setDefaultInstr(instr:Instruction): this.type = {
    defaultInstr = Some(instr)
    this
  }

  def reset(): this.type = {
    mem.clear()
    defaultInstr = None
    addr = 0
    this
  }

  def getInstr(addr:Long): Instruction = if(mem.contains(addr) || defaultInstr.isEmpty) mem(addr) else defaultInstr.get

  def doSim(iCacheIf:MemBusIf)(implicit cd: ClockDomain) : Seq[SimThread] = {
    val reqQueue = new LinkedBlockingQueue[Tuple2[Long, BigInt]]()

    simTime()

    val reqMonitor = fork{
      iCacheIf.req.ready #= true
      while(true){
        cd.waitSamplingWhere(iCacheIf.req.valid.toBoolean && iCacheIf.req.ready.toBoolean)
        val addr = iCacheIf.req.addr.toLong
        val tag = iCacheIf.req.tag.toBigInt
        this.logger.trace(s"recv req: addr=${addr}, tag=${tag}")
        reqQueue.put((addr, tag))
      }
    }

    val rspDriver = fork{
      iCacheIf.rsp.valid #= false
      while(true){
        if(reqQueue.size > 0){
          val (addr, tag) = reqQueue.poll()
          val rspData = getInstr(addr)
          this.logger.trace(s"send rsp: addr=${addr}, tag=${tag}, instr=${rspData}, instr.encode=0x${rspData.encode().toString(16)}")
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
