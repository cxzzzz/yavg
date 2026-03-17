package yavg.test.trace

/**
 * Batch comparator for trace events.
 * Compares two complete event sequences with tolerance for out-of-order matching.
 */
object BatchComparator {

  /**
   * Compare two event sequences with tolerance for out-of-order matching.
   * Events are grouped by groupId and compared within each group.
   *
   * @param reference Reference event sequence (from emulator)
   * @param received  Received event sequence (from RTL)
   * @param tolerance Maximum position difference for matching events
   * @return Map of groupId to sequence of differences
   */
  def compare(reference: Seq[TraceEvent], received: Seq[TraceEvent], tolerance: Int): Map[Int, Seq[Difference]] = {
    val groupedRef = reference.groupBy(_.groupId)
    val groupedRecv = received.groupBy(_.groupId)

    (for (groupId <- groupedRef.keys ++ groupedRecv.keys) yield {
      val refEvents = groupedRef.getOrElse(groupId, Seq())
      val recvEvents = groupedRecv.getOrElse(groupId, Seq())

      val aligned = alignWithTolerance(refEvents, recvEvents, tolerance)

      val diffs = aligned.collect {
        case (Some(e1), Some(e2)) if e1.diff(e2).nonEmpty => e1.diff(e2).get
        case (None, Some(e2)) => Difference(None, Some(e2), "unexpected event", "")
        case (Some(e1), None) => Difference(Some(e1), None, "missing event", "")
      }

      groupId -> diffs
    }).toMap
  }

  /**
   * Align two event sequences with tolerance for out-of-order matching.
   * Uses greedy matching within tolerance window.
   */
  private def alignWithTolerance(
    ref: Seq[TraceEvent],
    recv: Seq[TraceEvent],
    tolerance: Int
  ): Seq[(Option[TraceEvent], Option[TraceEvent])] = {
    val result = scala.collection.mutable.ListBuffer[(Option[TraceEvent], Option[TraceEvent])]()
    val usedRef = scala.collection.mutable.Set[Int]()
    val usedRecv = scala.collection.mutable.Set[Int]()

    // Match reference events to received events within tolerance
    for (i <- ref.indices) {
      if (!usedRef.contains(i)) {
        var bestMatch: Option[Int] = None

        for (j <- recv.indices) {
          if (!usedRecv.contains(j)) {
            val distance = Math.abs(i - j)
            if (distance <= tolerance && ref(i).diff(recv(j)).isEmpty) {
              if (bestMatch.isEmpty || distance < Math.abs(i - bestMatch.get)) {
                bestMatch = Some(j)
              }
            }
          }
        }

        if (bestMatch.isDefined) {
          result.append((Some(ref(i)), Some(recv(bestMatch.get))))
          usedRef += i
          usedRecv += bestMatch.get
        }
      }
    }

    // Unmatched reference events
    for (i <- ref.indices if !usedRef.contains(i)) {
      result.append((Some(ref(i)), None))
    }

    // Unmatched received events
    for (j <- recv.indices if !usedRecv.contains(j)) {
      result.append((None, Some(recv(j))))
    }

    // Sort by average position
    result.sortBy {
      case (Some(e1), Some(e2)) => (ref.indexOf(e1) + recv.indexOf(e2)) / 2
      case (Some(e1), None) => ref.indexOf(e1)
      case (None, Some(e2)) => recv.indexOf(e2)
      case _ => Int.MaxValue
    }.toSeq
  }
}
