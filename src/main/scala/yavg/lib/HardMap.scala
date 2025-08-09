package yavg.lib

import spinal.core
import spinal.core.{Data, LocatedPendingError, MultiData, Nameable, NamedType, OwnableRef, ScalaLocated, SpinalError, assert}
import spinal.idslplugin.Location

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

object HardMap{
  def apply(content : Seq[NamedType[_ <: Data]]) : HardMap = {
    val ret = new HardMap()
    content.foreach(e => ret.add(e))
    ret
  }
}

class HardMap extends core.HardMap {
  override def clone(): Data = HardMap(this.storage.keys.toList).asInstanceOf[Data]
}
