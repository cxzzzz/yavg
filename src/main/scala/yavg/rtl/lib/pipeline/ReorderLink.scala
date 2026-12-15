package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.Stream
import spinal.lib.misc.pipeline._

case class ReorderLink(val depth: Int)(val up: Node, val down: Node)(
  val upSelect: UInt,
  val downSelect: UInt
) extends Link {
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
    assert(depth >= 2, s"ReorderLink ${this.getName()} depth must be at least 2, got $depth")
    assert(
      log2Up(depth) == upSelect.getWidth,
      s"${this.getName()} upSelect width mismatch: ${upSelect.getWidth} != ${log2Up(depth)}"
    )
    assert(
      log2Up(depth) == downSelect.getWidth,
      s"${this.getName()} downSelect width mismatch: ${downSelect.getWidth} != ${log2Up(depth)}"
    )

    new Composite(this) {
      val pack = PayloadBits(down.fromUp.payload.intersect(up.fromDown.payload).toSeq)
      val mem = Mem(Bits(pack.width bits), depth)
      val memValid = Reg(Bits(depth bits)) init 0

      val upStream = up.toStream(pack.pack)
      upStream.ready := !memValid(upSelect)
      when(upStream.fire) {
        mem.write(upSelect, upStream.payload)
        memValid(upSelect) := True
      }

      val downStream = Stream(Bits(pack.width bits))
      downStream.valid := memValid(downSelect)
      downStream.payload := mem(downSelect)
      when(downStream.fire) {
        memValid(downSelect) := False
      }
      down.driveFrom(downStream)((node, bits) => pack.unpack(node, bits))
    }
  }
}
