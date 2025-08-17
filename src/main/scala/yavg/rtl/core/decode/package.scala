package yavg.rtl.core

import spinal.core._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.Payload
import yavg.rtl.lib.MultiRange

import collection.mutable

package object decode {
  def DecodeList(e: (Payload[_ <: BaseType], Any)*) = List(e: _*)
  type DecodeListType = Seq[(Payload[_ <: BaseType], Any)]

  def FieldList(e: (Payload[_ <: BaseType], MultiRange)*) = List(e: _*)
  type FieldListType = Seq[(Payload[_ <: BaseType], MultiRange)]

  class FieldSpec[T <: BaseType](key : HardType[T]){
    var default : Option[MultiRange] = None
    val needs = mutable.LinkedHashMap[Masked, MultiRange]() //key, value

    def setDefault(value : MultiRange) = {
      default match {
        case Some(x) => assert(value == x)
        case None => default = Some(value)
      }
      this
    }
    def addNeeds(key : Masked, value : MultiRange): this.type = {
      needs.get(key) match {
        case Some(x) => assert(needs(key) == value, f"key (${key}): old value ${x} is not equal to new value ${value}")
        case None => needs(key) = value
      }
      this
    }

    def addNeeds(keys : Seq[Masked], value : MultiRange): this.type = {
      keys.foreach(addNeeds(_, value))
      this
    }
  }
}
