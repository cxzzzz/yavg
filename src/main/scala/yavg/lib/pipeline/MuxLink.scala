package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.StreamMux
import yavg.lib.HardMap
import yavg.lib.pipeline.{HardMapExt, HardMapObjExt, NodeExt}

case class MuxLink(val ups:Seq[Node], val down:Node)(val select: UInt) extends Link{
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

      val mux = new StreamMux(HardMap(payloads), ups.length)
      mux.io.select := select
      for (i <- ups.indices) {
        mux.io.inputs(i).translateWith(ups(i).toStream(node => HardMap(payloads).assignFromNode(node)))
      }
      down.driveFrom(mux.io.output)((node, data) => node.assignFromHardMap(data.asInstanceOf[HardMap]))
    }
  }
}
