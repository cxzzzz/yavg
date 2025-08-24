package yavg.isa

import spinal.core._
import spinal.lib.misc.pipeline.Payload

trait Operand extends Area

abstract class RegOperand(dataWidth:Int, addrWidth:Int) extends Operand{
  val addr = Payload(UInt(addrWidth bits))
  val valid = Payload(Bool())
  val value = Payload(Bits(dataWidth bits))
}

case class RegSrcOperand(dataWidth:Int, addrWidth:Int) extends RegOperand(dataWidth, addrWidth)
case class RegDstOperand(dataWidth:Int, addrWidth:Int) extends RegOperand(dataWidth, addrWidth){
  val strb = Payload(Bits(dataWidth/8 bits))
}

case class ImmOperand(dataWidth:Int) extends Operand{
  val value = Payload(Bits(dataWidth bits))
}


