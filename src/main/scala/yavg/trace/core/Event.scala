package yavg.trace.core

import yavg.trace.{Difference, TraceEvent}

//case class MemBusReqEvent(write: Boolean, addr: BigInt, data: BigInt, strb: BigInt, flags: BigInt, tag: BigInt)
//case class MemBusRspEvent(data: BigInt, tag: BigInt)
//case class RegFileRdEvent(addr: Int, data: Seq[BigInt])
//case class RegFileWrEvent(addr: Int, data: Seq[BigInt], strb:BigInt, mask:BigInt)

case class RegFileEvent(threadId:Int, pc:BigInt, write: Boolean, addr:BigInt, data:BigInt, strb: BigInt) extends TraceEvent {
  override def groupId: Int = threadId
  override def diff(other: TraceEvent): Option[Difference] = {
    other match {
      case other: RegFileEvent if this == other => None
      case other: RegFileEvent => Some(Difference( Some(this), Some(other), differenceType = "regfile", details = "regfile diff"))
    }
  }
}