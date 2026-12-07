package yavg.rtl.lib

import spinal.core._
import spinal.lib.misc.pipeline.{NamedTypeKey, Node}

package object pipeline {

  /** Packs/unpacks a deduplicated sequence of pipeline payload keys into a flat Bits vector. */
  private[pipeline] case class PayloadBits(rawKeys: Seq[NamedTypeKey]) {
    val keys: Seq[NamedTypeKey] = rawKeys.distinct
    private val widths: Seq[Int] = keys.map(_.tpe().getBitsWidth)
    val width: Int = widths.sum

    def pack(node: Node): Bits = {
      val bits = Bits(width bits)
      var offset = 0
      for ((k, w) <- keys.zip(widths)) {
        bits(offset, w bits) := node(k).asBits
        offset += w
      }
      bits
    }

    def unpack(node: Node, bits: Bits): Unit = {
      var offset = 0
      for ((k, w) <- keys.zip(widths)) {
        node(k).assignFromBits(bits(offset, w bits))
        offset += w
      }
    }
  }
}
