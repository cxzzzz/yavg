package yavg.test.cases

import yavg.isa.{Instruction, OperandWrapper}
import org.scalacheck.Gen

object InstrRandomizer {
  def sample[T<: Instruction](instr: T):T = {
    instr.operands.foreach{
      case wrapper: OperandWrapper[_, _] =>
        val width = wrapper.bitRange.getWidth
        val value = Gen.choose[Long](0, (1L << width) - 1).sample.get
        wrapper.apply(value)
    }
    instr
  }
}
