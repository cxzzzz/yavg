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
    diffWithTolerance(events1, events2, 0)
  }

  def diffWithTolerance(events1:Seq[TraceEvent], events2: Seq[TraceEvent], tolerance: Int) : Map[Int,Seq[Difference]] = {
    val groupedEvents1 = events1.groupBy(_.groupId)
    val groupedEvents2 = events2.groupBy(_.groupId)

    for(groupId <- groupedEvents1.keys ++ groupedEvents2.keys) yield {
      (groupId, {
        val events1 = groupedEvents1.getOrElse(groupId, Seq())
        val events2 = groupedEvents2.getOrElse(groupId, Seq())

        val alignedEvents = alignWithTolerance(events1, events2, tolerance)
        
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

  // 简单的乱序匹配算法，在指定范围内查找匹配项
  def alignWithTolerance(events1: Seq[TraceEvent], events2: Seq[TraceEvent], tolerance: Int): Seq[Tuple2[Option[TraceEvent], Option[TraceEvent]]] = {
    val result = scala.collection.mutable.ListBuffer[(Option[TraceEvent], Option[TraceEvent])]()
    val used1 = scala.collection.mutable.Set[Int]()  
    val used2 = scala.collection.mutable.Set[Int]()  
    
    for (i <- events1.indices) {
      if (!used1.contains(i)) {
        var bestMatch: Option[(Int, Int)] = None  // (j, score)
        
        for (j <- 0 until events2.length) {
          if (!used2.contains(j)) {
            val distance = Math.abs(i - j)
            if (distance <= tolerance) {
              if (events1(i).diff(events2(j)).isEmpty) {
                if (bestMatch.isEmpty || distance < Math.abs(i - bestMatch.get._1)) {
                  bestMatch = Some((j, distance))
                }
              }
            }
          }
        }
        
        if (bestMatch.isDefined) {
          result.append((Some(events1(i)), Some(events2(bestMatch.get._1))))
          used1 += i
          used2 += bestMatch.get._1
        }
      }
    }
    
    for (i <- events1.indices) {
      if (!used1.contains(i)) {
        result.append((Some(events1(i)), None))
      }
    }
    
    for (j <- events2.indices) {
      if (!used2.contains(j)) {
        result.append((None, Some(events2(j))))
      }
    }
    
    result.sortBy {
      case (Some(e1), Some(e2)) => (events1.indexOf(e1) + events2.indexOf(e2)) / 2
      case (Some(e1), None) => events1.indexOf(e1)
      case (None, Some(e2)) => events2.indexOf(e2)
      case _ => Int.MaxValue
    }.toSeq
  }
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