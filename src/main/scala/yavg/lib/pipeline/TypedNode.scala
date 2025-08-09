package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline.Node
import spinal.lib.Stream

object TypedNode {
  implicit def TypedNodePayloadAccess[T <: Area](node: TypedNode[T]): T = {
    node.payloadArea
  }
}
class TypedNode[T <: Area](val payloadArea: T) extends Node {
}
