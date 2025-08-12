package yavg.isa

import spinal.core.{AreaRoot, LiteralBuilder}
import yavg.lib.MultiRange


object Riscv32 extends AreaRoot{
  val RS1 = SrcOperand(dataWidth = 32, addrWidth = 5)
  val RS2 = SrcOperand(dataWidth = 32, addrWidth = 5)
  val RD = DstOperand(dataWidth = 32, addrWidth = 5)

  protected abstract class Riscv32Instr extends Instr {

    override def encode(): BigInt = {
      uop.key.value | operandToBitRange.map{
        case (operand, bitRange) =>
          assert(bitRange.ranges.length == 1, "only support one range")
          val range = bitRange.ranges.head
          val addrValue = operandToAddrValue(operand)
          assert(addrValue < (BigInt(1) << range.length))
          addrValue << range.start
      }.reduce(_ | _)
    }
  }

  abstract class RType extends Riscv32Instr {
    val RS1 = registerOperand(Riscv32.RS1,  MultiRange(20 to 24))
    val RS2 = registerOperand(Riscv32.RS2, MultiRange(15 to 19))
    val RD = registerOperand(Riscv32.RD, MultiRange(7 to 11))
  }

  case class ADD() extends RType { val uop = SingleDecoding(M"0000000----------000-----0110011") }
  case class SUB() extends RType { val uop = SingleDecoding(M"0100000----------000-----0110011") }
  case class SLL() extends RType { val uop = SingleDecoding(M"0000000----------001-----0110011") }
  case class SLT() extends RType { val uop = SingleDecoding(M"0000000----------010-----0110011") }
  case class SLTU() extends RType { val uop = SingleDecoding(M"0000000----------011-----0110011") }
  case class XOR() extends RType { val uop = SingleDecoding(M"0000000----------100-----0110011") }
  case class SRL() extends RType { val uop = SingleDecoding(M"0000000----------101-----0110011") }
  case class SRA() extends RType { val uop = SingleDecoding(M"0100000----------101-----0110011") }
  case class OR() extends RType { val uop = SingleDecoding(M"0000000----------110-----0110011") }
  case class AND() extends RType { val uop = SingleDecoding(M"0000000----------111-----0110011") }
}
