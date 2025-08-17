package yavg.rtl.lib

import spinal.core._

case class MaskedVec[T <: Data](valueGen: T, valueNum: Int) extends Bundle{
  val value = Vec.fill(valueNum){cloneOf(valueGen)}
  val mask = Bits(valueNum bits)

  override def clearAll(): this.type = {
    mask := 0
    value.assignDontCare()
    this
  }

  def setOne(idx: Int)(assignment: T => Unit): this.type= {S
    mask(idx) := True
    assignment(value(idx))
    this
  }
  def setOne(idx: UInt)(assignment: T => Unit): this.type= {
    mask(idx) := True
    assignment(value(idx))
    this
  }
}

case class MaskedBits(bitWidth: Int) extends Bundle{
  val value = Bits(bitWidth bits)
  val mask = Bits(bitWidth bits)

  override def clearAll(): this.type = {
    mask := 0
    value.assignDontCare()
    this
  }
  def setOne(idx: Int)(assignment: Bool => Unit): this.type = {
    mask(idx) := True
    assignment(value(idx))
    this
  }
  def setOne(idx: UInt)(assignment: Bool => Unit): this.type = {
    mask(idx) := True
    assignment(value(idx))
    this
  }
}

object MaskedExt {
  implicit class VecExt[T <: Data](val original: Vec[T]) {
    def assignFromMaskedData(from:MaskedVec[T]) {
      assert(from.value.size == original.size)
      for (idx <- 0 until original.size) {
        when(from.mask(idx)) {
          original(idx) := from.value(idx)
        }
      }
    }
  }
  implicit class BitsExt(val original: Bits) {
    def assignFromMaskedData(from:MaskedBits) {
      assert(from.value.getWidth == original.getWidth)
      for(idx <- 0 until original.getWidth){
        when(from.mask(idx)) {
          original(idx) := from.value(idx)
        }
      }
    }
  }
}

