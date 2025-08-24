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

abstract class OperandWrapper[T <: Operand, IT <: Instruction](val operand: T, val bitRange:MultiRange) {
  def encode(): BigInt
  def apply(any: BigInt): IT
  def apply():BigInt
  def name: String = operand.toString
}

object OperandWrapper {
  implicit def toOperand[T <: Operand, IT <: Instruction](wrapper: OperandWrapper[T, IT]): T = wrapper.operand
}


object RegOperandWrapper {
  implicit def toValue[IT<:Instruction](wrapper: RegOperandWrapper[IT]): NamedType[Bits] = wrapper.operand.value
}

class RegOperandWrapper[IT <: Instruction](operand: RegOperand, bitRange:MultiRange)(instr: IT) extends OperandWrapper[RegOperand, IT](operand, bitRange) {
  private var _addr = 0
  override def apply(addr: BigInt)  = {
    assert(bitRange.ranges.length == 1, "Only one range supported")
    assert(addr < (BigInt(1) << bitRange.ranges.head.length))
    this._addr = addr.toInt
    instr
  }
  override def apply():BigInt = _addr

  def addr = _addr
  override def encode(): BigInt = {
    assert(bitRange.ranges.length == 1, "Only one range supported")
    addr << bitRange.ranges.head.start
  }
}

object ImmOperandWrapper {
  implicit def toValue[IT<:Instruction](wrapper: ImmOperandWrapper[IT]): NamedType[Bits] = wrapper.operand.value
}

class ImmOperandWrapper[IT <: Instruction](operand: ImmOperand, bitRange:MultiRange)(instr: IT) extends OperandWrapper[ImmOperand,IT](operand, bitRange){
  private var _value = BigInt(0)
  def apply(value: BigInt)  = {
    assert(bitRange.ranges.length == 1, "Only one range supported")
    val length = bitRange.ranges.head.length
    assert(value < (BigInt(1) << length), f"value ${value} larger than range of ${length}")
    assert(value >= -(BigInt(1) << (length-1)), f"value ${value} smaller than range of ${length}")
    this._value = value
    instr
  }

  override def apply(): BigInt = _value

  def value = _value

  override def encode(): BigInt ={
    import yavg.rtl.lib.BigIntUtil._
    assert(bitRange.ranges.length == 1, "Only one range supported")
    unsigned(value, bitRange.getWidth) << bitRange.ranges.head.start
  }
}


trait Instruction {
  val uop: SingleDecoding
  val operands = mutable.ArrayBuffer[OperandWrapper[_, _]]()

  def registerOperand(operand: RegOperand, bitRange:MultiRange): RegOperandWrapper[this.type] = {
    val wrapper = new RegOperandWrapper[this.type](operand, bitRange)(this)
    operands += wrapper
    wrapper
  }

  def registerOperand(operand: ImmOperand, bitRange:MultiRange): ImmOperandWrapper[this.type] = {
    val wrapper = new ImmOperandWrapper[this.type](operand, bitRange)(this.asInstanceOf[this.type])
    operands += wrapper
    wrapper
  }

  override def toString: String = {
    val operandValueString = operands.map(op=> f"${op.name}=${op()}").mkString(",")
    s"${this.getClass.getSimpleName}(${operandValueString})"
  }

  def encode(): BigInt
}



