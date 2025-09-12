package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{IMM_I, IMM_SHIFTI, RD, RS1, RS2}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.core.schedule.ScheduleService

class CsrPlugin(gp:GlobalParam) extends ExecutePlugin{

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, CSRRS, CSRRC = newElement()
  }

  val pre = during setup new Area{
    val op = Payload(OPType())
    decodeDefault(op -> OPType.NONE)

    add(Vortex.CSRRS()).decode(op -> OPType.CSRRS)
    add(Vortex.CSRRC()).decode(op -> OPType.CSRRC)

    val wbNode = host[IssueService].addWriteBackNode(RD, 1)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }

  val logic = during build new Area{
    val inNode, opNode, outNode = new Node()
    inNode >> opNode >-> outNode
    //TODO: should use FK(synchronous = true)
    outNode >> FK(synchronous = false) >> Seq(pre.wbNode, pre.rwNode)

    val op = new opNode.Area{
      when(this.isFiring){
        assert(RS1.addr === 0x0, "CSR access must use x0 as rs1")
      }

      pre.rwNode.updatePC.setIdle()
      RD.strb.setAll()

      switch(this(IMM_I.value)){
        is(0xCC0){
          for(i <- 0 until gp.threadNumPerWarp){
            this(RD.value, i) := i
          }
        }

        is(0xCC1){
          for(i <- 0 until gp.threadNumPerWarp){
            this(RD.value, i) := gp.warpId.asBits.resized
          }
        }

        is(0xF14){
          for(i <- 0 until gp.threadNumPerWarp){
            this(RD.value, i) := (gp.warpId*gp.threadNumPerWarp + i).asBits.resized
          }
        }

        default{
          for(i <- 0 until gp.threadNumPerWarp){
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }
  }
}
