package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._

case class DemuxLink(val up: Node, val downs: Seq[Node])(val select: UInt) extends Link {
  up.down = this
  downs.foreach(_.up = this)

  override def ups: Seq[Node] = Seq(up)

  override def propagateDown(): Unit = {
    propagateDownAll()
    downs.foreach(_.valid)
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    if (downs.exists(_.ctrl.ready.nonEmpty)) up.ready
    if (downs.exists(_.ctrl.cancel.nonEmpty)) up.cancel
  }

  override def build(): Unit = {
    assert(downs.nonEmpty, s"DemuxLink ${this.getName()} requires at least one downstream node")
    new Composite(this) {
      for ((d, i) <- downs.zipWithIndex) {
        d.valid := up.isValid && (select === i)
      }

      if (up.ctrl.ready.nonEmpty) {
        up.ready := Vec(downs.map(_.isReady))(select)
      }

      if (up.ctrl.cancel.nonEmpty) {
        up.cancel := Vec(downs.map(_.isCancel))(select)
      }

      for (d <- downs) {
        val payloads = d.fromUp.payload.intersect(up.fromDown.payload)
        for (key <- payloads) {
          d(key) := up(key)
        }
      }
    }
  }
}
