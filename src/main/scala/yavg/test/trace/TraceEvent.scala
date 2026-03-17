package yavg.test.trace

/** Base trait for trace events that can be compared. */
trait TraceEvent {
  /** Compare this event with another, returning None if equal. */
  def diff(other: TraceEvent): Option[Difference]

  /** Group identifier for organizing events during comparison. */
  def groupId: Int
}

/** Represents a difference between two trace events. */
case class Difference(
  event1: Option[TraceEvent],
  event2: Option[TraceEvent],
  differenceType: String,
  details: String
)

/** Trace event for register file write operations. */
case class RegFileEvent(
  threadId: Int,
  pc: BigInt,
  write: Boolean,
  addr: BigInt,
  data: BigInt,
  strb: BigInt
) extends TraceEvent {

  override def groupId: Int = threadId

  override def diff(other: TraceEvent): Option[Difference] = {
    other match {
      case other: RegFileEvent if this == other => None
      case other: RegFileEvent => Some(Difference(
        Some(this), Some(other),
        differenceType = "regfile",
        details = "regfile diff"
      ))
      case _ => Some(Difference(
        Some(this), Some(other),
        differenceType = "type mismatch",
        details = s"expected RegFileEvent, got ${other.getClass.getSimpleName}"
      ))
    }
  }
}
