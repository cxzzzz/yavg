package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.StreamArbiterFactory
import spinal.lib.misc.pipeline._
import yavg.rtl.lib

case class ArbiterLink(val arbiterFactory: Option[StreamArbiterFactory] = None )(val ups:Seq[Node], val down:Node) extends Link{
  down.up = this
  ups.foreach(_.down = this)

  override def downs: Seq[Node] = Seq(down)

  override def propagateDown(): Unit = {
    propagateDownAll()
    down.valid
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    ups.foreach(_.ready)
  }

  override def build(): Unit = {
    new Composite(this) {
      val payloads = ups.flatMap(_.fromDown.payload).intersect(down.fromUp.payload.toSeq)
      val arbiter = arbiterFactory.getOrElse(StreamArbiterFactory.roundRobin).build(lib.HardMap(payloads), ups.length)

      for (i <- ups.indices) {
        arbiter.io.inputs(i) << ups(i).toStream(node => lib.HardMap(payloads).assignFromNode(node))
      }
      down.driveFrom(arbiter.io.output)((node, data) => node.assignFromHardMap(data.asInstanceOf[lib.HardMap]))
    }
  }
}
