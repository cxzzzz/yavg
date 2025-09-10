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

class CtrlFlowPlugin(gp:GlobalParam) extends ExecutePlugin{

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, JAL, JALR, BEQ, BNE, BLT, BLTU, BGE, BGEU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())
    decodeDefault(op -> OPType.NONE)
    add(Vortex.JAL()).decode(op -> OPType.JAL)
    add(Vortex.JALR()).decode(op -> OPType.JALR)

    add(Vortex.BEQ()).decode(op -> OPType.BEQ)
    add(Vortex.BNE()).decode(op -> OPType.BNE)
    add(Vortex.BLT()).decode(op -> OPType.BLT)
    add(Vortex.BLTU()).decode(op -> OPType.BLTU)
    add(Vortex.BGE()).decode(op -> OPType.BGE)
    add(Vortex.BGEU()).decode(op -> OPType.BGEU)

    val wbNode = host[IssueService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }

  val logic = during build new Area {
    val inNode, opNode, outNode = new Node()

    inNode >> opNode >-> outNode
    outNode >>FK(synchronous = false) >> Seq(pre.wbNode, pre.rwNode)

    val op = new opNode.Area {
      val lastActiveThreadId = OHToUInt(OHMasking.last(this (gp.threadMask).asBools))
      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs1Value = rs1Values(lastActiveThreadId)

      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))
      val rs2Value = rs2Values(lastActiveThreadId)

      val newPC = UInt(gp.pcWidth bits).assignDontCare()
      val updatePC = Bool()

      switch(this(pre.op)){
        is(OPType.JAL){
          newPC := (gp.pc.intoSInt + this(Vortex.JAL().IMM).asSInt * 2).asUInt.resized
          updatePC := True
        }
        is(OPType.JALR){
          newPC := (rs1Value.asSInt + this(Vortex.JALR().IMM).asSInt).asUInt.resized
          updatePC := True
        }

        default{
          newPC := (gp.pc.intoSInt + this(IMM_I.value).asSInt * 2).asUInt.resized
          switch(this(pre.op)){
            is(OPType.BEQ){
              updatePC := rs1Value === rs2Value
            }
            is(OPType.BNE){
              updatePC := rs1Value =/= rs2Value
            }
            is(OPType.BLT){
              updatePC := rs1Value.asSInt < rs2Value.asSInt
            }
            is(OPType.BLTU){
              updatePC := rs1Value.asUInt < rs2Value.asUInt
            }
            is(OPType.BGE){
              updatePC := rs1Value.asSInt >= rs2Value.asSInt
            }
            is(OPType.BGEU){
              updatePC := rs1Value.asUInt >= rs2Value.asUInt
            }
            default{
              updatePC := False
            }
          }
        }
      }
      pre.rwNode.updatePC.payload := newPC
      pre.rwNode.updatePC.valid := updatePC

      when(this.valid){
        assert(newPC % gp.instrByte === 0, "Jump PC must be aligned to 4 bytes")
      }

      for (i <- 0 until gp.threadNumPerWarp) {
        this(RD.value, i) := (gp.pc + gp.instrByte).asBits
      }
      RD.strb.setAll()

    }
  }
}
