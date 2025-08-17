package yavg.rtl.lib

import spinal.core
import spinal.core.{Data, NamedType}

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
