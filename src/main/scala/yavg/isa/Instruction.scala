package yavg.isa

import scribe.AnyLogging
import spinal.core._
import spinal.lib.logic.Masked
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
  def decode(value: BigInt): Unit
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
    MultiRange.encode(bitRange, addr)
  }
  override def decode(value: BigInt): Unit = {
    apply(MultiRange.decode(bitRange, value))
  }
}

object ImmOperandWrapper {
  implicit def toValue[IT<:Instruction](wrapper: ImmOperandWrapper[IT]): NamedType[Bits] = wrapper.operand.value
}

class ImmOperandWrapper[IT <: Instruction](operand: ImmOperand, bitRange:MultiRange)(instr: IT) extends OperandWrapper[ImmOperand,IT](operand, bitRange){
  private var _value = BigInt(0)
  def apply(value: BigInt)  = {
    val width = bitRange.getWidth
    assert(value < (BigInt(1) << width), f"value ${value} larger than range of ${width}")
    assert(value >= -(BigInt(1) << (width-1)), f"value ${value} smaller than range of ${width}")
    this._value = value
    instr
  }

  override def apply(): BigInt = _value

  def value = _value

  override def encode(): BigInt ={
    import yavg.lib.BigIntUtil._
    MultiRange.encode(bitRange, unsigned(value, bitRange.getWidth))
  }

  override def decode(value: BigInt): Unit = {
    apply(MultiRange.decode(bitRange, value))
  }
}

trait Instruction {
  val uop: SingleDecoding
  val operands = mutable.ArrayBuffer[OperandWrapper[_, _]]()
  val width: Int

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

  def encode(): BigInt = {
    (Seq(uop.key.value) ++ operands.map(_.encode)).combinations(2).foreach{values => assert((values(0) & values(1)) == 0)}
    uop.key.value | operands.map(_.encode).foldLeft(BigInt(0))(_ | _)
  }

  override def clone(): this.type = {
    val instr: this.type = this.getClass.newInstance().asInstanceOf[this.type]
    instr
  }

  def decode(value: BigInt):Option[this.type] = {
    if((uop.key.careAbout & value) == uop.key.value){
      val instr: this.type = this.clone().asInstanceOf[this.type]
      instr.operands.foreach(operand => operand.decode(value))
      Some(instr)
    } else {
      None
    }
  }
}

object Instruction {
  def decode(data: Array[Byte], suppoortedInstrs:Seq[Instruction]): Map[Long, Instruction] = {
    assert( suppoortedInstrs.map(_.width).distinct.length == 1, s"Instruction width must be the same" )
    assert( suppoortedInstrs.head.width%8 == 0, s"Instruction width must be aligned to byte" )
    val instrByte = suppoortedInstrs.head.width/8
    val decodedInstrs = mutable.Map[Long, Instruction]()
    var curAddr: Long = 0
    for(i <- 0 until data.length/instrByte) {
      var encodedInstr = BigInt(0)
      for(j <- 0 until instrByte) {
        encodedInstr = encodedInstr | (BigInt(data(i*instrByte+j) & 0xff) << (j * 8))
      }
      val instrs = suppoortedInstrs.map(_.decode(encodedInstr)).filter(_.nonEmpty)
      instrs.size match {
        case 0 =>
          this.logger.warn(s"ICacheEmu: can not decode instr at addr=0x${curAddr.toHexString}, value=0x${encodedInstr.toString(16)}")
        case 1 => {
          this.logger.trace(s"ICacheEmu: decode instr at addr=0x${curAddr.toHexString}, instr=${instrs.head.get}")
          decodedInstrs(curAddr) = instrs.head.get
        }
        case _ => throw new Exception(s"ICacheEmu: multiple instr decoded at addr=0x${curAddr.toHexString}")
      }
      curAddr = curAddr + instrByte
    }
    decodedInstrs.toMap
  }
}



