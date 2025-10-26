package yavg.trace

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer


class OpTrace[T](val warpId:Int, val pc:Long, val op:T) {
  override def equals(obj: Any): Boolean = {
    obj match {
      case other: OpTrace[T] => pc == other.pc && op == other.op
      case _ => false
    }
  }
}

/*object OpTrace {
  type InstrAccessTrace = OpTrace[Instruction]
  type MemBusReqTrace = OpTrace[MemBusReqEvent]
  type MemBusRspTrace = OpTrace[MemBusRspEvent]
  type RegFileRdTrace = OpTrace[RegFileRdEvent]
  type RegFileWrTrace = OpTrace[RegFileWrEvent]
}*/

class OpTraceSeq[T <: OpTrace[_]] {
  val seq: ArrayBuffer[T] = mutable.ArrayBuffer()
  def add(trace: T): Unit = seq += trace
  def seqByWarp: Map[Int, Seq[T]] = seq.toSeq.groupBy(x => x.warpId)

  override def equals(obj: Any): Boolean = {
    obj match {
      case other: OpTraceSeq[T] => {
        seqByWarp == other.seqByWarp
      }
      case _ => false
    }
  }
}
