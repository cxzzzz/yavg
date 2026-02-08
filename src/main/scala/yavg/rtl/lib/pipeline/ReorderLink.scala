package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.Stream
import spinal.lib.misc.pipeline._
import yavg.rtl.lib

case class ReorderLink(val depth:Int)(val up:Node, val down:Node)(val upSelect:UInt, val downSelect:UInt) extends Link {

  down.up = this
  up.down = this

  override def ups: Seq[Node] = Seq(up)
  override def downs: Seq[Node] = Seq(down)

  override def propagateDown(): Unit = {
    propagateDownAll()
    if(up.ctrl.valid.nonEmpty) down.valid
  }

  override def propagateUp(): Unit = {
    propagateUpAll()
    if(down.ctrl.ready.nonEmpty) up.ready
  }

  override def build(): Unit = {
    new Composite(this) {

      val payloads = down.fromUp.payload.intersect(up.fromDown.payload).toSeq
      val mem = Mem(lib.HardMap(payloads), depth)

      assert(log2Up(depth) == upSelect.getWidth, s"${this.getName()} upSelect width mismatch: ${upSelect.getWidth} != ${log2Up(depth)}")
      assert(log2Up(depth) == downSelect.getWidth, s"${this.getName()} downSelect width mismatch: ${downSelect.getWidth} != ${log2Up(depth)}")

      val memValid = Reg(Bits(depth bits)) init 0

      val upStream = up.toStream(node =>lib.HardMap(payloads).assignFromNode(node))
      when(upStream.fire) {
        mem.write(upSelect, upStream.payload)
        assert(memValid(upSelect) === False)
        memValid(upSelect) := True
      }
      upStream.ready := !memValid(upSelect)

      val downStream = Stream(lib.HardMap(payloads))
      downStream.valid := memValid(downSelect)
      downStream.payload  := mem(downSelect)
      when(downStream.fire) {
        memValid(downSelect) := False
      }
      down.driveFrom(downStream)((node, data) => node.assignFromHardMap(data))
    }
  }
}
