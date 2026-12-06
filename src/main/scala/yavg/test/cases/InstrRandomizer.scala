package yavg.test.cases

import yavg.isa.{Instruction, OperandWrapper}

import scala.util.Random

object InstrRandomizer {
  def sample[T <: Instruction](instr: T, rng: Random): T = {
    instr.operands.foreach {
      case wrapper: OperandWrapper[_, _] =>
        val width = wrapper.bitRange.getWidth
        val value = if (width <= 30) {
          BigInt(rng.nextInt(1 << width))
        } else {
          BigInt(width, rng)
        }
        wrapper.apply(value)
    }
    instr
  }
}
