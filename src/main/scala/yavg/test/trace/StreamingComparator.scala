package yavg.test.trace

import scala.collection.mutable

class StreamingComparator[E <: TraceEvent](
  reference: Seq[E],
  tolerance: Int
) {
  // Group by groupId
  private val groupedRef = reference.groupBy(_.groupId)
    .map { case (gid, events) => gid -> events.toIndexedSeq }

  // Used flags for each groupId
  private val usedMap = groupedRef.map { case (gid, events) =>
    gid -> mutable.ArrayBuffer.fill(events.length)(false)
  }

  // Received count for each groupId
  private val recvCounts = mutable.Map[Int, Int]()

  // Pending received queue for each groupId (unmatched events)
  private val pendingReceived = mutable.Map[Int, mutable.Queue[E]]()

  def check(received: E): Option[Difference] = {
    val gid = received.groupId
    val ref = groupedRef.getOrElse(gid, IndexedSeq.empty)
    val used = usedMap.getOrElse(gid, mutable.ArrayBuffer())
    val pending = pendingReceived.getOrElseUpdate(gid, mutable.Queue())
    val i = recvCounts.getOrElseUpdate(gid, 0)

    // 1. Try to match received in reference
    // Match range [max(0, i-tolerance), min(len-1, i+tolerance)]
    val minIdx = (i - tolerance).max(0)
    val maxIdx = (i + tolerance).min(ref.length - 1)

    var matched = false
    for (j <- minIdx to maxIdx if !matched) {
      if (!used(j) && ref(j).diff(received).isEmpty) {
        used(j) = true
        matched = true
      }
    }

    if (!matched) {
      // Not matched, add to pending queue
      pending.enqueue(received)
    }

    recvCounts(gid) = i + 1

    // 2. Try to match pending events with reference
    // Check if reference[i-tolerance-1] is expired (should have been matched)
    val expiredIdx = i - tolerance - 1
    if (expiredIdx >= 0 && expiredIdx < ref.length && !used(expiredIdx)) {
      // Try to find match in pending
      val pendingMatch = pending.indices.find { idx =>
        ref(expiredIdx).diff(pending(idx)).isEmpty
      }
      if (pendingMatch.isDefined) {
        used(expiredIdx) = true
        pending.remove(pendingMatch.get)
      } else {
        // Reference event expired and cannot be matched
        return Some(Difference(Some(ref(expiredIdx)), None, "reference not matched", ""))
      }
    }

    None
  }

  def finish(): Seq[Difference] = {
    // Check if all reference events are matched and if there are remaining pending events
    val refDiffs = for {
      (gid, ref) <- groupedRef
      used = usedMap(gid)
      i <- ref.indices if !used(i)
    } yield Difference(Some(ref(i)), None, "reference not matched at end", "")

    val pendingDiffs = for {
      (gid, pending) <- pendingReceived
      event <- pending
    } yield Difference(None, Some(event), "received not matched at end", "")

    (refDiffs ++ pendingDiffs).toSeq
  }
}
