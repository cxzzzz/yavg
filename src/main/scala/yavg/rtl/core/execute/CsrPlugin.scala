package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, IMM_SHIFTI, RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.core.schedule.ScheduleService

class CsrPlugin(cp:YavgCoreParam) extends ExecutePlugin{

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val CSRRS, CSRRC = newElement()
  }

  val pre = during setup new Area{
    val op = Payload(OPType())
    decodeDefault(ScheduleService.earlyResume -> True)

    add(Yavg.CSRRS()).decode(op -> OPType.CSRRS)
    add(Yavg.CSRRC()).decode(op -> OPType.CSRRC)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 1)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }

  val logic = during build new Area{
    val inNode, opNode, outNode = new Node()
    inNode >> opNode >-> outNode
    //TODO: should use FK(synchronous = true)
    outNode >> ForkL(synchronous = false) >> Seq(pre.wbNode, pre.rwNode)

    val op = new opNode.Area{
      when(this.isFiring){
        assert(RS1.addr === 0x0, "CSR access must use x0 as rs1")
      }

      pre.rwNode.updatePC.setIdle()
      RD.strb.setAll()

      switch(this(IMM_I.value)){
        is(Yavg.CSR.TID){
          for(i <- 0 until cp.threadNumPerWarp){
            this(RD.value, i) := i
          }
        }

        is(Yavg.CSR.WID){
          for(i <- 0 until cp.threadNumPerWarp){
            this(RD.value, i) := cp.warpId.asBits.resized
          }
        }

        is(Yavg.CSR.TMASK){
          for(i <- 0 until cp.threadNumPerWarp){
            this(RD.value, i) := this(cp.threadMask).resized
          }
        }

        is(Yavg.CSR.GID){
          for(i <- 0 until cp.threadNumPerWarp){
            this(RD.value, i) := (cp.warpId*cp.threadNumPerWarp + i).asBits.resized
          }
        }

        default{
          for(i <- 0 until cp.threadNumPerWarp){
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }
  }
}
