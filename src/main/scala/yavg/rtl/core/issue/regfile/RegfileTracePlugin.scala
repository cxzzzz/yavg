package yavg.rtl.core.issue.regfile

import spinal.core.{Bits, Vec, assert, log2Up}
import spinal.lib.misc.pipeline.Node
import spinal.core.sim._
import spinal.core._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.lib.plugin.Plugin
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.rtl.lib.pipeline.{NoPayloadArea, TypedNode}
import yavg.test.trace.{HardTrace, RegFileEvent}

import scala.collection.mutable

class RegfileTracePlugin(cp:YavgCoreParam) extends FiberPlugin with RegfileService with HardTrace[RegFileEvent]{

  lazy val regfile = host.list[RegfileService with Plugin].filter(_.priority < this.priority).sortBy(_.priority).last

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    regfile.addSrcOperand(src)
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    regfile.addDstOperand(dst)
  }

  val writeBackNodes = mutable.ArrayBuffer[(TypedNode[NoPayloadArea], RegDstOperand)]()

  override def addWriteBackNode(rd: RegDstOperand, priority: Int): TypedNode[NoPayloadArea] = {
    val node = regfile.addWriteBackNode(rd, priority)
    node(rd.valid).simPublic()
    node(rd.addr).simPublic()
    for(i <- 0 until cp.threadNumPerWarp) node(rd.value, i).simPublic()
    node(rd.strb).simPublic()
    node(cp.warpId).simPublic()
    node(cp.threadMask).simPublic()
    node(cp.pc).simPublic()
    node.valid.simPublic()
    node.ready.simPublic()
    writeBackNodes += Tuple2(node, rd)
    node
  }


  override def addWriteBackNode(priority: Int) = ???/* = {
    val node = regfile.addWriteBackNode(priority)
    node(node.payloads.addr).simPublic()
    node(node.payloads.value).simPublic()
    node(node.payloads.strb).simPublic()
    node(node.payloads.mask).simPublic()
    node(cp.warpId).simPublic()
    node(cp.threadMask).simPublic()
    node(cp.pc).simPublic()
    node.valid.simPublic()
    node.ready.simPublic()
    writeBackNodes += node
    node
  }*/

  override def record(): Unit = {
    reset()
    for( (node, rd) <- writeBackNodes){
      fork{
        while(true){
          node.valid.clockDomain.waitSampling()
          if(node.valid.toBoolean && node.ready.toBoolean && node(rd.valid).toBoolean && node(rd.addr).toBigInt != 0){
            val threadMasks = node(cp.threadMask).toBooleans
            val warpId = node(cp.warpId).toInt
            val pc = node(cp.pc).toBigInt
            for(i <- 0 until cp.threadNumPerWarp){
              if(threadMasks(i)){
                val threadId = warpId * cp.threadNumPerWarp + i
                val event = new RegFileEvent( threadId, pc = pc,
                  write = true, addr = node(rd.addr).toBigInt, data = node(rd.value, i).toBigInt,
                  strb = node(rd.strb).toBigInt
                )
                add(event)
              }
            }
          }
        }
      }
    }
  }

  override def setRegfileSimPublic(): Unit = regfile.setRegfileSimPublic()

  override def readRegfileSim(warpId: Int, threadId: Int, addr: Int): BigInt =
    regfile.readRegfileSim(warpId, threadId, addr)

}
