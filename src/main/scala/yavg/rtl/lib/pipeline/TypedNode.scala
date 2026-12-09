package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline.{Node, Payload => SpinalPayload}

object TypedNode {
  implicit def TypedNodePayloadAccess[T <: PayloadArea](node: TypedNode[T]): T = {
    node.payloads
  }
}

class TypedNode[T <: PayloadArea](val payloads: T) extends Node

class PayloadArea extends AreaRoot {
  object Payload {
    def apply[T <: Data](gen: => T): SpinalPayload[T] = SpinalPayload(gen)
    def apply[T <: Data](gen: HardType[T]): SpinalPayload[T] = SpinalPayload(gen.craft())
  }
}

case class NoPayloadArea() extends PayloadArea


