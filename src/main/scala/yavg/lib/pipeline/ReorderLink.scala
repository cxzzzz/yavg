package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{NoData, Stream, StreamFifo}
import yavg.lib.HardMap
import yavg.lib.pipeline.{HardMapExt, HardMapObjExt, NodeExt}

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
      val mem = Mem(HardMap(payloads), depth)

      assert(log2Up(depth) == upSelect.getWidth)
      assert(log2Up(depth) == downSelect.getWidth)

      val memValid = Reg(Bits(depth bits)) init 0

      val upStream = up.toStream(node =>HardMap(payloads).assignFromNode(node))
      when(upStream.fire) {
        mem.write(upSelect, upStream.payload)
        assert(memValid(upSelect) === False)
        memValid(upSelect) := True
      }
      upStream.ready := memValid(upSelect)

      val downStream = Stream(HardMap(payloads))
      downStream.valid := memValid(downSelect)
      downStream.payload  := mem(downSelect)
      when(downStream.fire) {
        memValid(downSelect) := False
      }
      down.driveFrom(downStream)((node, data) => node.assignFromHardMap(data))
    }
  }
}
