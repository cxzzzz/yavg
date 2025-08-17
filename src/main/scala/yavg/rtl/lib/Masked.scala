package yavg.rtl.lib

import spinal.core._

case class MaskedVec[T <: Data](valueGen: T, valueNum: Int) extends Bundle{
  val value = Vec.fill(valueNum){cloneOf(valueGen)}
  val mask = Bits(valueNum bits)

  def setAllInactive() {
    mask := 0
    value.assignDontCare()
  }
  def setActive(idx: Int)(assignment: T => Unit): Unit = {
    mask(idx) := True
    assignment(value(idx))
  }
  def setActive(idx: UInt)(assignment: T => Unit): Unit = {
    mask(idx) := True
    assignment(value(idx))
  }
}

case class MaskedBits(bitWidth: Int) extends Bundle{
  val value = Bits(bitWidth bits)
  val mask = Bits(bitWidth bits)

  def setAllInactive() {
    mask := 0
    value.assignDontCare()
  }
  def setActive(idx: Int)(assignment: Bool => Unit): Unit = {
    mask(idx) := True
    assignment(value(idx))
  }
  def setActive(idx: UInt)(assignment: Bool => Unit): Unit = {
    mask(idx) := True
    assignment(value(idx))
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

