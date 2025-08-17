package yavg.rtl.lib

import spinal.core.{BaseType, HardType}
import spinal.lib.logic.Masked

class DecodingSpec[T <: BaseType](key : HardType[T]) extends spinal.lib.logic.DecodingSpec[T](key) {
  override def setDefault(value: Masked) = {
    default match {
      case Some(x) => assert(x == value, f"old default value ${x} is not equal to new default value ${value}")
      case None => default = Some(value)
    }
    this
  }
}