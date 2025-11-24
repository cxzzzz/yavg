package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{IMM_I, IMM_L, IMM_SHIFTI, RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService


class IntAluPlugin(gp:GlobalParam) extends ExecutePlugin {

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, ADD,SUB,SLT, XOR,OR,AND, SLL, SRL, SRA, SLTU, LUI,
      MUL, MULH, MULHSU, MULHU,
      DIV, DIVU, REM, REMU = newElement()
  }


  val pre = during setup new Area{
    val intOp = Payload(OPType())
    val isImm = Payload(Bool())
    val isShiftImm = Payload(Bool())
    val addPC = Payload(Bool())

    decodeDefault(intOp -> OPType.NONE)
    decodeDefault(isImm -> False)
    decodeDefault(isShiftImm -> False)
    add(Vortex.ADD()).decode(intOp -> OPType.ADD, isImm -> False)
    add(Vortex.SUB()).decode(intOp -> OPType.SUB, isImm -> False)
    add(Vortex.SLL()).decode(intOp -> OPType.SLL, isImm -> False)
    add(Vortex.SLT()).decode(intOp -> OPType.SLT, isImm -> False)
    add(Vortex.SLTU()).decode(intOp -> OPType.SLTU, isImm -> False)
    add(Vortex.SRL()).decode(intOp -> OPType.SRL, isImm -> False)
    add(Vortex.SRA()).decode(intOp -> OPType.SRA, isImm -> False)
    add(Vortex.XOR()).decode(intOp -> OPType.XOR, isImm -> False)
    add(Vortex.OR()).decode(intOp -> OPType.OR, isImm -> False)
    add(Vortex.AND()).decode(intOp -> OPType.AND, isImm -> False)

    add(Vortex.MUL()).decode(intOp -> OPType.MUL, isImm -> False)
    add(Vortex.MULH()).decode(intOp -> OPType.MULH, isImm -> False)
    add(Vortex.MULHSU()).decode(intOp -> OPType.MULHSU, isImm -> False)
    add(Vortex.MULHU()).decode(intOp -> OPType.MULHU, isImm -> False)

    add(Vortex.DIV()).decode(intOp -> OPType.DIV, isImm -> False)
    add(Vortex.REM()).decode(intOp -> OPType.REM, isImm -> False)
    add(Vortex.DIVU()).decode(intOp -> OPType.DIVU, isImm -> False)
    add(Vortex.REMU()).decode(intOp -> OPType.REMU, isImm -> False)


    add(Vortex.ADDI()).decode(intOp -> OPType.ADD, isImm -> True)
    add(Vortex.XORI()).decode(intOp -> OPType.XOR, isImm -> True)
    add(Vortex.ORI()).decode(intOp -> OPType.OR, isImm -> True)
    add(Vortex.ANDI()).decode(intOp -> OPType.AND, isImm -> True)
    add(Vortex.SLTI()).decode(intOp -> OPType.SLT, isImm -> True)
    add(Vortex.SLTIU()).decode(intOp -> OPType.SLTU, isImm -> True)
    add(Vortex.SLLI()).decode(intOp -> OPType.SLL , isImm -> True, isShiftImm -> True)
    add(Vortex.SRLI()).decode(intOp -> OPType.SRL, isImm -> True, isShiftImm -> True)
    add(Vortex.SRAI()).decode(intOp -> OPType.SRA, isImm -> True, isShiftImm -> True)

    add(Vortex.LUI()).decode(intOp -> OPType.LUI, addPC -> False)
    add(Vortex.AUIPC()).decode(intOp -> OPType.LUI, addPC -> True)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area{

    val inNode, opNode, aluNode = new Node()
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >> FK(synchronous = false)>> Seq(opNode, rwNode)
    opNode >> aluNode >-> wbNode

    val RS2Value = Payload(Bits(32 bits))
    val op = new opNode.Area{
      val immExt = Mux(pre.isShiftImm, IMM_SHIFTI.value.resize(32 bits), IMM_I.value.asSInt.resize(32 bits).asBits)
      val immLExt = (Mux[UInt](pre.addPC, gp.pc, 0) + (IMM_L.value << 12).asUInt).asBits

      for(i <- 0 until gp.threadNumPerWarp){
        when(pre.intOp === OPType.LUI){
          this(RS2Value, i) := immLExt
        } otherwise {
          this(RS2Value, i) := Mux(pre.isImm, immExt, this (RS2.value, i))
        }
      }
    }

    val rw = new rwNode.Area{
      this(rwNode.updatePC).setIdle()
    }

    val alu = new aluNode.Area{
      this(RD.strb).setAll()

      for(i <- 0 until gp.threadNumPerWarp){
        switch(this(pre.intOp)){
          is(OPType.ADD){
            this(RD.value, i) := (this(RS1.value, i).asSInt + this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.SUB){
            this(RD.value, i) := (this(RS1.value, i).asSInt - this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.SLL){
            this(RD.value, i) := (this(RS1.value, i) << this(RS2Value, i)(4 downto 0).asUInt).asBits.resized
          }
          is(OPType.SRL){
            this(RD.value, i) := (this(RS1.value, i) >> this(RS2Value, i)(4 downto 0).asUInt).resized
          }
          is(OPType.SRA){
            this(RD.value, i) := (this(RS1.value, i).asSInt >> this(RS2Value, i)(4 downto 0).asUInt).asBits.resized
          }
          is(OPType.SLT){
            this(RD.value, i) := (this(RS1.value, i).asSInt < this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.SLTU){
            this(RD.value, i) := (this(RS1.value, i).asUInt < this(RS2Value, i).asUInt).asBits.resized
          }
          is(OPType.XOR){
            this(RD.value, i) := this(RS1.value, i) ^ this(RS2Value, i)
          }
          is(OPType.OR){
            this(RD.value, i) := this(RS1.value, i) | this(RS2Value, i)
          }
          is(OPType.AND){
            this(RD.value, i) := this(RS1.value, i) & this(RS2Value, i)
          }
          is(OPType.LUI){
            this(RD.value, i) := this(RS2Value, i)
          }
          is(OPType.MUL){
            this(RD.value, i) := (this(RS1.value, i).asSInt * this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.MULH){
            this(RD.value, i) := (this(RS1.value, i).asSInt * this(RS2Value, i).asSInt)(63 downto 32).asBits
          }
          is(OPType.MULHSU){
            this(RD.value, i) := (this(RS1.value, i).asSInt * this(RS2Value, i).asUInt.intoSInt)(63 downto 32).asBits
          }
          is(OPType.MULHU){
            this(RD.value, i) := (this(RS1.value, i).asUInt * this(RS2Value, i).asUInt)(63 downto 32).asBits
          }
          is(OPType.DIV){
            this(RD.value, i) := (this(RS1.value, i).asSInt / this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.DIVU){
            this(RD.value, i) := (this(RS1.value, i).asUInt / this(RS2Value, i).asUInt).asBits.resized
          }
          is(OPType.REM){
            this(RD.value, i) := (this(RS1.value, i).asSInt % this(RS2Value, i).asSInt).asBits.resized
          }
          is(OPType.REMU){
            this(RD.value, i) := (this(RS1.value, i).asUInt % this(RS2Value, i).asUInt).asBits.resized
          }

          default{
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }
  }
}
