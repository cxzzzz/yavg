package yavg.lib.pipeline

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.StreamFifo
import yavg.lib.HardMap
import yavg.lib.pipeline.{HardMapExt, HardMapObjExt, NodeExt}

case class FifoLink(depth:Int,val fifoGen:Option[(Int,HardMap)=>StreamFifo[HardMap]] = None)(val up:Node, val down:Node) extends Link{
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

  implicit def NamedTypeKeyToNamedType[T <: Data](key: NamedTypeKey): Payload[T] = Payload(key.tpe()).setPartialName(key.toString()).asInstanceOf[Payload[T]]
  implicit def NamedTypeKeySeqToNamedTypeSeq[T <: Data](keys: Seq[NamedTypeKey]): Seq[Payload[T]] = keys.map(key => key)

  override def build(): Unit = {
    new Composite(this) {
      val payloads = down.fromUp.payload.intersect(up.fromDown.payload).toSeq
      val fifo = fifoGen.getOrElse((depth:Int,hm:HardMap)=>StreamFifo(hm, depth,latency = 1))(depth,HardMap(payloads))
      fifo.io.push.translateWith(up.toStream((node) => HardMap(payloads).assignFromNode(node)))
      down.driveFrom(fifo.io.pop)((node, data)=> node.assignFromHardMap(data.asInstanceOf[HardMap]))
    }
  }
}
