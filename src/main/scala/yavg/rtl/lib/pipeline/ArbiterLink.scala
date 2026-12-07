package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.{MuxOH, NoData, StreamArbiterFactory}
import spinal.lib.misc.pipeline._

case class ArbiterLink(val arbiterFactory: Option[StreamArbiterFactory] = None)(
  val ups: Seq[Node],
  val down: Node
) extends Link {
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
    assert(ups.nonEmpty, s"ArbiterLink ${this.getName()} requires at least one upstream node")
    new Composite(this) {
      val arbiter = arbiterFactory
        .getOrElse(StreamArbiterFactory.roundRobin)
        .build(NoData(), ups.length)

      for ((u, i) <- ups.zipWithIndex) {
        arbiter.io.inputs(i).valid := u.isValid
        u.ready := arbiter.io.inputs(i).ready
      }

      if (down.ctrl.valid.nonEmpty) {
        down.valid := arbiter.io.output.valid
      }
      arbiter.io.output.ready := down.isReady || down.isCancel

      if (down.ctrl.cancel.nonEmpty) {
        for ((u, i) <- ups.zipWithIndex) {
          u.cancel := down.isCancel && arbiter.io.chosenOH(i)
        }
      }

      for (key <- down.fromUp.payload if ups.exists(_.fromDown.payload.contains(key))) {
        assert(
          ups.forall(_.fromDown.payload.contains(key)),
          s"ArbiterLink ${this.getName()}: payload $key is not driven by all upstream nodes"
        )
        down(key) := MuxOH(arbiter.io.chosenOH, ups.map(_(key)))
      }
    }
  }
}
