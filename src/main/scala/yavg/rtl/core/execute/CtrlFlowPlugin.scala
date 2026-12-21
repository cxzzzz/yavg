package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, IMM_SHIFTI, RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService

class CtrlFlowPlugin(cp:YavgCoreParam) extends ExecutePlugin{

  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val JAL, JALR, BEQ, BNE, BLT, BLTU, BGE, BGEU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())
    decodeDefault(ScheduleService.earlyResume -> False)
    add(Yavg.JAL()).decode(op -> OPType.JAL)
    add(Yavg.JALR()).decode(op -> OPType.JALR)

    add(Yavg.BEQ()).decode(op -> OPType.BEQ)
    add(Yavg.BNE()).decode(op -> OPType.BNE)
    add(Yavg.BLT()).decode(op -> OPType.BLT)
    add(Yavg.BLTU()).decode(op -> OPType.BLTU)
    add(Yavg.BGE()).decode(op -> OPType.BGE)
    add(Yavg.BGEU()).decode(op -> OPType.BGEU)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }

  val logic = during build new Area {
    val inNode, opNode, outNode = new Node()

    inNode >> opNode >-> outNode
    outNode >>ForkL(synchronous = false) >> Seq(pre.wbNode, pre.rwNode)

    val op = new opNode.Area {
      val lastActiveThreadId = OHToUInt(OHMasking.last(this (cp.threadMask).asBools))
      val rs1Values = Vec((0 until cp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs1Value = rs1Values(lastActiveThreadId)

      val rs2Values = Vec((0 until cp.threadNumPerWarp).map(this(RS2.value, _)))
      val rs2Value = rs2Values(lastActiveThreadId)

      val newPC = UInt(cp.pcWidth bits).assignDontCare()
      val updatePC = Bool()

      switch(this(pre.op)){
        is(OPType.JAL){
          newPC := (cp.pc.intoSInt + this(Yavg.JAL().IMM).asSInt * 2).asUInt.resized
          updatePC := True
        }
        is(OPType.JALR){
          newPC := (rs1Value.asSInt + this(Yavg.JALR().IMM).asSInt).asUInt.resized
          updatePC := True
        }

        default{
          newPC := (cp.pc.intoSInt + this(IMM_I.value).asSInt * 2).asUInt.resized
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
        assert(newPC % cp.instrByte === 0, "Jump PC must be aligned to 4 bytes")
      }

      for (i <- 0 until cp.threadNumPerWarp) {
        this(RD.value, i) := (cp.pc + cp.instrByte).asBits
      }
      RD.strb.setAll()

    }
  }
}
