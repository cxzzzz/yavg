package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline.{Node, Payload}
import spinal.lib.Stream

import scala.collection.mutable




object TypedNode {
  implicit def TypedNodePayloadAccess[T <: PayloadArea](node: TypedNode[T]): T = {
    node.payloads
  }
}
class TypedNode[T <: PayloadArea](val payloads: T) extends Node {
}

class TypedNodePayload[T <: Data, BT <: PayloadArea](gen: => T)(implicit val bundleClass: Class[BT]) extends Payload(gen){
  override def equals(obj: Any): Boolean = {
    obj match {
      case that: TypedNodePayload[_,_] =>
        this.name == that.name && this.getClass == that.getClass && this.bundleClass == that.bundleClass
      case _ => false
    }
  }
  override def hashCode(): Int = {
    (name, getClass).hashCode()
  }
}

class PayloadArea extends AreaRoot {
  implicit val bundleClass = this.getClass
  object Payload{
    def apply[T <: Data](gen : => T) = new TypedNodePayload(gen)
    def apply[T <: Data](gen : HardType[T]) = new TypedNodePayload(gen.craft())
  }
}

