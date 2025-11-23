package yavg.trace

import spinal.sim.SimThread

import scala.collection.mutable.ArrayBuffer

trait TraceEvent {
  def diff(other: TraceEvent): Option[Difference]
  def groupId: Int
}

object TraceEvent {
  def align(events1: Seq[TraceEvent], events2: Seq[TraceEvent], tolerance: Long = 0): Seq[Tuple2[Option[TraceEvent], Option[TraceEvent]]]= {
      for(idx <- 0 until (events1.length max events2.length)) yield {
        val event1 = if(idx < events1.length) Some(events1(idx)) else None
        val event2 = if(idx < events2.length) Some(events2(idx)) else None
        (event1, event2)
      }
  }

  def diff(events1:Seq[TraceEvent], events2: Seq[TraceEvent]) : Map[Int,Seq[Difference]] = {
    val groupedEvents1 = events1.groupBy(_.groupId)
    val groupedEvents2 = events2.groupBy(_.groupId)

    for(groupId <- groupedEvents1.keys ++ groupedEvents2.keys) yield {
      (groupId, {
        val events1 = groupedEvents1.getOrElse(groupId, Seq())
        val events2 = groupedEvents2.getOrElse(groupId, Seq())

        val alignedEvents = TraceEvent.align(events1, events2)
        (for ((alignedEvent, idx) <- alignedEvents.zipWithIndex) yield {
          alignedEvent match {
            case (Some(event1), Some(event2)) => event1.diff(event2)
            case (None, Some(event2)) => Some(Difference(None, Some(event2), "missing event1", ""))
            case (Some(event1), None) => Some(Difference(Some(event1), None, "missing event2", ""))
          }
        }).filter(_.nonEmpty).flatten
      })
    }
  }.toMap
}


case class Difference(
      event1: Option[TraceEvent],
      event2: Option[TraceEvent],
      differenceType: String,
      details: String)

trait Trace[E<: TraceEvent] {
  val events = new ArrayBuffer[E]()
  def add(event: E) = {
    events += event
  }

  def reset() = {
    events.clear()
  }
}

trait HardTrace[E<:TraceEvent] extends Trace[E] {
  def record(): Unit
}