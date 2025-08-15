package yavg.isa

import spinal.core.{AreaRoot, LiteralBuilder}
import yavg.GlobalParam
import yavg.lib.MultiRange
import yavg.simulator.{SimContext, ThreadIndependentInstructionModel, WarpIndependentInstructionModel}

import collection.{immutable, mutable}

class Riscv32SimContext(gp:GlobalParam) extends SimContext(gp){
  assert(gp.gpRegisterNum == 32)
  assert(gp.xlen == 32)

  val regfiles = Seq.fill(gp.warpNum){
    Seq.fill(gp.threadNumPerWarp){
      new {
        val mem = mutable.ArrayBuffer.fill[BigInt](gp.gpRegisterNum){0}
        def read(addr:Int): BigInt = {
          val value = mem(addr)
          assert(value >= 0 && value < (BigInt(1) << gp.xlen))
          value
        }
        def write(addr:Int, value:BigInt) = {
          if(addr > 0) {
            val maskedValue = value & ((BigInt(1) << gp.xlen) - 1)
            val unsignedValue = if (maskedValue < 0) {
              maskedValue + (BigInt(1) << gp.xlen)
            } else maskedValue
            mem(addr) = unsignedValue
          }
        }
      }
    }
  }
}

object Riscv32 extends AreaRoot{
  val RS1 = SrcOperand(dataWidth = 32, addrWidth = 5)
  val RS2 = SrcOperand(dataWidth = 32, addrWidth = 5)
  val RD = DstOperand(dataWidth = 32, addrWidth = 5)

  protected abstract class Riscv32Instr extends Instruction {
    override def encode(): BigInt = {
      uop.key.value | (operandToBitRange.map{
        case (operand, bitRange) =>
          assert(bitRange.ranges.length == 1, "only support one range")
          val range = bitRange.ranges.head
          val addrValue = operandToAddrValue(operand)
          assert(addrValue < (BigInt(1) << range.length))
          BigInt(addrValue) << range.start
      }.reduce(_ | _))
    }
  }

  abstract class RType extends Riscv32Instr with ThreadIndependentInstructionModel[Riscv32SimContext] {
    val RS1 = registerOperand(Riscv32.RS1,  MultiRange(20 to 24))
    val RS2 = registerOperand(Riscv32.RS2, MultiRange(15 to 19))
    val RD = registerOperand(Riscv32.RD, MultiRange(7 to 11))


    def signed(value: BigInt): BigInt = {
      val sign: Boolean = ((value >> (32 - 1)) & 1) == 1
      if (sign) {value - (BigInt(1) << 32)} else value
    }

    def simOp(rs1: BigInt, rs2: BigInt): BigInt
    override def threadSim(threadId: Int)(implicit ctx: Riscv32SimContext): Unit = {
      import ctx.gp
      val warpId = threadId / gp.threadNumPerWarp
      val threadIdinWarp = threadId % gp.threadNumPerWarp
      val regfile = ctx.regfiles(warpId)(threadIdinWarp)
      val rs1Value = regfile.read(RS1.addr)
      val rs2Value = regfile.read(RS2.addr)
      val rdValue = simOp(rs1Value, rs2Value)
      regfile.write(RD.addr, rdValue)
    }
  }

  case class ADD() extends RType {
    val uop = SingleDecoding(M"0000000----------000-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 + rs2
  }
  case class SUB() extends RType {
    val uop = SingleDecoding(M"0100000----------000-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 - rs2
  }
  case class SLL() extends RType {
    val uop = SingleDecoding(M"0000000----------001-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 << rs2.toInt
  }
  case class SLT() extends RType {
    val uop = SingleDecoding(M"0000000----------010-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = { if(signed(rs1) < signed(rs2)) 1 else 0 }
  }
  case class SLTU() extends RType {
    val uop = SingleDecoding(M"0000000----------011-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = { if(rs1 < rs2) 1 else 0 }
  }
  case class XOR() extends RType {
    val uop = SingleDecoding(M"0000000----------100-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 ^ rs2
  }
  case class SRL() extends RType {
    val uop = SingleDecoding(M"0000000----------101-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 >> rs2.toInt
  }
  case class SRA() extends RType {
    val uop = SingleDecoding(M"0100000----------101-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = signed(rs1) >> rs2.toInt
  }
  case class OR() extends RType {
    val uop = SingleDecoding(M"0000000----------110-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 | rs2
  }
  case class AND() extends RType {
    val uop = SingleDecoding(M"0000000----------111-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 & rs2
  }

  case class TMC() extends Riscv32Instr with WarpIndependentInstructionModel[Riscv32SimContext] {
    val RS1 = registerOperand(Riscv32.RS1,  MultiRange(20 to 24))
    val uop = SingleDecoding(M"0001000----------000-----0000000") //TODO: TMC uop
    override def warpSim(warpId: Int)(implicit ctx: Riscv32SimContext): Unit = {
        val oldTMasks = ctx.threadMasks(warpId)
        val firstActiveThreadIndex = oldTMasks.indexWhere(_.get) max 0

        val newTmasks = ctx.regfiles(warpId)(firstActiveThreadIndex).read(RS1.addr)
        for(i <- 0 until ctx.gp.threadNumPerWarp){
          val newTMask = ((newTmasks >> i) & 1) == 1
          ctx.threadMasks(warpId)(i).update(newTMask)
        }
    }
  }

}

