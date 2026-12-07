package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._

case class MuxLink(val ups: Seq[Node], val down: Node)(val select: UInt) extends Link {
  down.up = this
  ups.foreach(_.down = this)

  override def downs: Seq[Node] = Seq(down)

  override def propagateDown(): Unit = {
    propagateDownAll()
    if (ups.exists(_.ctrl.valid.nonEmpty)) down.valid
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    ups.foreach(_.ready)
    if (down.ctrl.cancel.nonEmpty) ups.foreach(_.cancel)
  }

  override def build(): Unit = {
    assert(ups.nonEmpty, s"MuxLink ${this.getName()} requires at least one upstream node")
    new Composite(this) {
      if (down.ctrl.valid.nonEmpty) {
        down.valid := Vec(ups.map(_.isValid))(select)
      }

      for ((u, i) <- ups.zipWithIndex) {
        u.ready := down.isReady && (select === i)
      }

      if (down.ctrl.cancel.nonEmpty) {
        for ((u, i) <- ups.zipWithIndex) {
          u.cancel := down.isCancel && (select === i)
        }
      }

      for (key <- down.fromUp.payload if ups.exists(_.fromDown.payload.contains(key))) {
        assert(
          ups.forall(_.fromDown.payload.contains(key)),
          s"MuxLink ${this.getName()}: payload $key is not driven by all upstream nodes"
        )
        down(key) := Vec(ups.map(_(key)))(select)
      }
    }
  }
}
