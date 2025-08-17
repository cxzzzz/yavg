package yavg.isa

import spinal.core._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.Payload
import yavg.GlobalParam
import yavg.rtl.lib.MultiRange

import collection.mutable

abstract class MicroOp(keys: Seq[MaskedLiteral]) {
  def keysMasked = keys.map(Masked.apply)
}
case class SingleDecoding(key : MaskedLiteral) extends MicroOp(Seq(key)) with Nameable {
  override def toString = s"${getName("")} $key"
}

abstract class Operand(dataWidth:Int, addrWidth:Int) extends Area{
  val addr = Payload(UInt(addrWidth bits))
  val valid = Payload(Bool())
  val value = Payload(Bits(dataWidth bits))
}

case class SrcOperand(dataWidth:Int, addrWidth:Int) extends Operand(dataWidth, addrWidth)
case class DstOperand(dataWidth:Int, addrWidth:Int) extends Operand(dataWidth, addrWidth)


trait Instruction {
  val uop: SingleDecoding
  val operandToBitRange = mutable.Map[Operand, MultiRange]()
  val operandToAddrValue = mutable.Map[Operand, Int]()

  case class OperandWrapper[T <: Operand,IT <: Instruction](operand: T)(instr: IT) {
    def apply(addr: Int)  = {
      operandToAddrValue(operand) = addr
      instr
    }
    def addr = operandToAddrValue(operand)
  }

  def registerOperand[T <: Operand](operand: T, bitRange:MultiRange): OperandWrapper[T, this.type] = {
    operandToBitRange += Tuple2(operand, bitRange)
    OperandWrapper[T, this.type](operand)(this.asInstanceOf[this.type])
  }

  override def toString: String = {
    s"${this.getClass.getSimpleName}(${operandToAddrValue.mkString(",")})"
  }

  def encode(): BigInt
}



