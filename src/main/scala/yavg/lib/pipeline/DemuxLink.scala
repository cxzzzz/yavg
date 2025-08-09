package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{StreamDemux, StreamMux}
import yavg.lib.HardMap

case class DemuxLink(val up:Node, val downs:Seq[Node])(val select: UInt) extends Link{
  up.down = this
  downs.foreach(_.up = this)

  override def ups: Seq[Node] = Seq(up)

  override def propagateDown(): Unit = {
    propagateDownAll()
    downs.foreach(_.valid)
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    up.ready
  }

  override def build(): Unit = {
    new Composite(this) {
      val payloads = downs.flatMap(_.fromUp.payload).intersect(up.fromDown.payload.toSeq)

      val demux = new StreamDemux(HardMap(payloads), downs.length)
      demux.io.select := select
      demux.io.input << up.toStream(node => HardMap(payloads).assignFromNode(node))

      for (i <- downs.indices) {
        downs(i).driveFrom(demux.io.outputs(i))((node, data) => node.assignFromHardMap(data.asInstanceOf[HardMap]))
      }
    }
  }
}
