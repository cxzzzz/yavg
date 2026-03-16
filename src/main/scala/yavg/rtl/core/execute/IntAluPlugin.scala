package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, IMM_L, IMM_SHIFTI, RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService


class IntAluPlugin(cp:YavgCoreParam) extends ExecutePlugin {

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
    add(Yavg.ADD()).decode(intOp -> OPType.ADD, isImm -> False)
    add(Yavg.SUB()).decode(intOp -> OPType.SUB, isImm -> False)
    add(Yavg.SLL()).decode(intOp -> OPType.SLL, isImm -> False)
    add(Yavg.SLT()).decode(intOp -> OPType.SLT, isImm -> False)
    add(Yavg.SLTU()).decode(intOp -> OPType.SLTU, isImm -> False)
    add(Yavg.SRL()).decode(intOp -> OPType.SRL, isImm -> False)
    add(Yavg.SRA()).decode(intOp -> OPType.SRA, isImm -> False)
    add(Yavg.XOR()).decode(intOp -> OPType.XOR, isImm -> False)
    add(Yavg.OR()).decode(intOp -> OPType.OR, isImm -> False)
    add(Yavg.AND()).decode(intOp -> OPType.AND, isImm -> False)

    add(Yavg.MUL()).decode(intOp -> OPType.MUL, isImm -> False)
    add(Yavg.MULH()).decode(intOp -> OPType.MULH, isImm -> False)
    add(Yavg.MULHSU()).decode(intOp -> OPType.MULHSU, isImm -> False)
    add(Yavg.MULHU()).decode(intOp -> OPType.MULHU, isImm -> False)

    add(Yavg.DIV()).decode(intOp -> OPType.DIV, isImm -> False)
    add(Yavg.REM()).decode(intOp -> OPType.REM, isImm -> False)
    add(Yavg.DIVU()).decode(intOp -> OPType.DIVU, isImm -> False)
    add(Yavg.REMU()).decode(intOp -> OPType.REMU, isImm -> False)


    add(Yavg.ADDI()).decode(intOp -> OPType.ADD, isImm -> True)
    add(Yavg.XORI()).decode(intOp -> OPType.XOR, isImm -> True)
    add(Yavg.ORI()).decode(intOp -> OPType.OR, isImm -> True)
    add(Yavg.ANDI()).decode(intOp -> OPType.AND, isImm -> True)
    add(Yavg.SLTI()).decode(intOp -> OPType.SLT, isImm -> True)
    add(Yavg.SLTIU()).decode(intOp -> OPType.SLTU, isImm -> True)
    add(Yavg.SLLI()).decode(intOp -> OPType.SLL , isImm -> True, isShiftImm -> True)
    add(Yavg.SRLI()).decode(intOp -> OPType.SRL, isImm -> True, isShiftImm -> True)
    add(Yavg.SRAI()).decode(intOp -> OPType.SRA, isImm -> True, isShiftImm -> True)

    add(Yavg.LUI()).decode(intOp -> OPType.LUI, addPC -> False)
    add(Yavg.AUIPC()).decode(intOp -> OPType.LUI, addPC -> True)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area{

    val inNode, opNode, aluNode = new Node()
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >> ForkL(synchronous = false)>> Seq(opNode, rwNode)
    opNode >> aluNode >-> wbNode

    val RS2Value = Payload(Bits(32 bits))
    val op = new opNode.Area{
      val immExt = Mux(pre.isShiftImm, IMM_SHIFTI.value.resize(32 bits), IMM_I.value.asSInt.resize(32 bits).asBits)
      val immLExt = (Mux[UInt](pre.addPC, cp.pc, 0) + (IMM_L.value << 12).asUInt).asBits

      for(i <- 0 until cp.threadNumPerWarp){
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

      for(i <- 0 until cp.threadNumPerWarp){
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
            // RISC-V spec: DIV by zero returns -1, overflow returns MIN_INT
            val dividend = this(RS1.value, i).asSInt
            val divisor = this(RS2Value, i).asSInt
            val quotient = dividend / divisor
            val isDivZero = divisor === 0
            val isOverflow = dividend === S"32'h80000000" && divisor === S(-1)
            this(RD.value, i) := Mux(isDivZero, B"32'hFFFFFFFF",
                                    Mux(isOverflow, B"32'h80000000",
                                        quotient.asBits.resized))
          }
          is(OPType.DIVU){
            // RISC-V spec: DIVU by zero returns 2^32-1
            val divisor = this(RS2Value, i).asUInt
            this(RD.value, i) := Mux(divisor === 0, B"32'hFFFFFFFF",
                                     (this(RS1.value, i).asUInt / divisor).asBits.resized)
          }
          is(OPType.REM){
            // RISC-V spec: REM by zero returns dividend, overflow returns 0
            val dividend = this(RS1.value, i).asSInt
            val divisor = this(RS2Value, i).asSInt
            val remainder = dividend % divisor
            val isDivZero = divisor === 0
            val isOverflow = dividend === S"32'h80000000" && divisor === S(-1)
            this(RD.value, i) := Mux(isDivZero, dividend.asBits,
                                    Mux(isOverflow, B"32'h0",
                                        remainder.asBits.resized))
          }
          is(OPType.REMU){
            // RISC-V spec: REMU by zero returns dividend
            val divisor = this(RS2Value, i).asUInt
            this(RD.value, i) := Mux(divisor === 0, this(RS1.value, i),
                                     (this(RS1.value, i).asUInt % divisor).asBits.resized)
          }

          default{
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }
  }
}
