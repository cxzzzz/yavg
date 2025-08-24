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

class JumpPlugin (gp:GlobalParam) extends ExecutePlugin{

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, JAL, JALR = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())
    decodeDefault(op -> OPType.NONE)
    add(Vortex.JAL()).decode(op -> OPType.JAL)
    add(Vortex.JALR()).decode(op -> OPType.JALR)

    val wbNode = host[IssueService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }

  val logic = during build new Area {
    val inNode, opNode, outNode = new Node()

    inNode >> opNode >-> outNode
    outNode >>FK(synchronous = false) >> Seq(pre.wbNode, pre.rwNode)

    val op = new opNode.Area {
      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val lastActiveThreadId = OHToUInt(OHMasking.last(this (gp.threadMask).asBools))
      val rs1Value = rs1Values(lastActiveThreadId)

      val newPC = UInt(gp.pcWidth bits).assignDontCare()

      switch(this(pre.op)){
        is(OPType.JAL){
          newPC := (gp.pc.intoSInt + this(Vortex.JAL().IMM).asSInt * 2).asUInt.resized
        }
        is(OPType.JALR){
          newPC := (rs1Value.asSInt + this(Vortex.JALR().IMM).asSInt).asUInt.resized
        }
      }
      when(this.valid){
        assert(newPC % gp.instrByte === 0, "Jump PC must be aligned to 4 bytes")
      }

      for (i <- 0 until gp.threadNumPerWarp) {
        this(RD.value, i) := (gp.pc + gp.instrByte).asBits
      }
      RD.strb.setAll()

      pre.rwNode.updatePC.valid := True
      pre.rwNode.updatePC.payload := newPC
    }
  }
}
