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


trait Instruction {
  val uop: SingleDecoding
  val operands = mutable.ArrayBuffer[OperandWrapper[_]]()

  abstract class OperandWrapper[T <: Operand](val operand: T, val bitRange:MultiRange) {
    def encode(): BigInt
  }

  val operandToAddrValue = mutable.Map[RegOperand, Int]()
  class RegOperandWrapper[IT <: Instruction](operand: RegOperand, bitRange:MultiRange)(instr: IT) extends OperandWrapper[RegOperand](operand, bitRange) {
    private var _addr: Option[Int] = None
    def apply(addr: Int)  = {
      assert(bitRange.ranges.length == 1, "Only one range supported")
      assert(addr < (BigInt(1) << bitRange.ranges.head.length))
      this._addr = Some(addr)
      instr
    }

    def addr = _addr.get
    override def encode(): BigInt = {
      assert(bitRange.ranges.length == 1, "Only one range supported")
      addr << bitRange.ranges.head.start
    }
  }
  def registerOperand(operand: RegOperand, bitRange:MultiRange): RegOperandWrapper[this.type] = {
    val wrapper = new RegOperandWrapper[this.type](operand, bitRange)(this)
    operands += wrapper
    wrapper
  }

  class ImmOperandWrapper[IT <: Instruction](operand: ImmOperand, bitRange:MultiRange)(instr: IT) extends OperandWrapper[ImmOperand](operand, bitRange){
    private var _value: Option[BigInt] = None
    def apply(value: BigInt)  = {
      assert(bitRange.ranges.length == 1, "Only one range supported")
      assert(value < (BigInt(1) << bitRange.ranges.head.length))
      this._value = Some(value)
      instr
    }
    def value = _value.get

    override def encode(): BigInt ={
      assert(bitRange.ranges.length == 1, "Only one range supported")
      value << bitRange.ranges.head.start
    }
  }
  def registerOperand[T <: ImmOperand](operand: T, bitRange:MultiRange): ImmOperandWrapper[this.type] = {
    val wrapper = new ImmOperandWrapper[this.type](operand, bitRange)(this.asInstanceOf[this.type])
    operands += wrapper
    wrapper
  }

  override def toString: String = {
    s"${this.getClass.getSimpleName}(${operandToAddrValue.mkString(",")})"
  }

  def encode(): BigInt
}



