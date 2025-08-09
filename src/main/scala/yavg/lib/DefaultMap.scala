package yavg.lib
import collection.mutable.LinkedHashMap
import scala.collection.mutable

class DefaultLinkedHashMap[K,V](default: => V) extends mutable.LinkedHashMap[K,V] {
  override def apply(key: K): V = {
    super.getOrElseUpdate(key, default)
  }
}
