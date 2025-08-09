package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{NoData, Stream, StreamFifo}
import yavg.lib.HardMap
import yavg.lib.pipeline.{HardMapExt, HardMapObjExt, NodeExt}

class ReorderLink(val depth:Int)(val up:Node, val down:Node)(val upAddr:UInt, val downAddr:UInt) extends Link {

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

      assert(log2Up(depth) == upAddr.getWidth)
      assert(log2Up(depth) == downAddr.getWidth)

      val memValid = Reg(Bits(depth bits)) init 0

      val upStream = up.toStream(node =>HardMap(payloads).assignFromNode(node))
      when(upStream.fire) {
        mem.write(upAddr, upStream.payload)
        assert(memValid(upAddr) === False)
        memValid(upAddr) := True
      }
      upStream.ready := memValid(upAddr)

      val downStream = Stream(HardMap(payloads))
      downStream.valid := memValid(downAddr)
      downStream.payload  := mem(downAddr)
      when(downStream.fire) {
        memValid(downAddr) := False
      }
      down.driveFrom(downStream)((node, data) => node.assignFromHardMap(data))
    }
  }
}
