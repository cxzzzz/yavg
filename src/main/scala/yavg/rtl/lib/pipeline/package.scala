package yavg.rtl.lib

import spinal.core._
import spinal.lib.misc.pipeline.{NamedTypeKey, Node}
import yavg.rtl.lib

package object pipeline {

  case class NamedTypeKeyWrapper[T <: Data](key:NamedTypeKey) extends NamedType[T](key.tpe().asInstanceOf[T]){
    this.setName(key.toString())
    override def equals(obj: Any): Boolean = obj match {
      case that: NamedTypeKeyWrapper[_] => key == that.key
      case _ => false
    }
    override def hashCode(): Int = key.hashCode()
  }

  implicit class HardMapExt(val hm: lib.HardMap) {
    def assignFromNode(node:Node): lib.HardMap = {
      hm.storage.map(_._1.asInstanceOf[NamedTypeKeyWrapper[Data]]).foreach(k => hm(k) := node(k.key))
      hm
    }
  }

  implicit class HardMapObjExt(val hm:lib.HardMap.type) {
    def apply(keys: Seq[NamedTypeKey]): lib.HardMap = lib.HardMap(keys.map(NamedTypeKeyWrapper(_)))
  }

  implicit class NodeExt(val node:Node) {
    def assignFromHardMap(hm:lib.HardMap):Unit = {
      hm.storage.map(_._1.asInstanceOf[NamedTypeKeyWrapper[Data]]).foreach(k => node(k.key) := hm(k))
    }
  }
}
