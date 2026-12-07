package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.StreamFifo
import spinal.lib.misc.pipeline._

case class FifoLink(
  depth: Int,
  val fifoGen: Option[(Int, HardType[Bits]) => StreamFifo[Bits]] = None
)(val up: Node, val down: Node)
    extends Link {
  down.up = this
  up.down = this

  override def ups: Seq[Node] = Seq(up)
  override def downs: Seq[Node] = Seq(down)

  override def propagateDown(): Unit = {
    propagateDownAll()
    down.valid
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    up.ready
  }

  override def build(): Unit = {
    new Composite(this) {
      val pack = PayloadBits(down.fromUp.payload.intersect(up.fromDown.payload).toSeq)
      val fifo = fifoGen
        .getOrElse((d: Int, t: HardType[Bits]) => StreamFifo(t, d, latency = 1))(
          depth,
          HardType(Bits(pack.width bits))
        )
      fifo.io.push << up.toStream(pack.pack)
      down.driveFrom(fifo.io.pop)((node, bits) => pack.unpack(node, bits))
    }
  }
}
