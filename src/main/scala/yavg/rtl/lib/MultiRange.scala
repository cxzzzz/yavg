package yavg.rtl.lib

import spinal.core._

case class MultiRange(val ranges: Seq[Range]) {
  ranges.foreach(range => assert(range.step == 1))
  def getWidth(): Int = ranges.map(_.length).sum
}

object MultiRange {

  def apply(head: Range, tail: Range*): MultiRange = new MultiRange(head +: tail)

  implicit class BitMultiRangeExt(val original: Bits) {
    def apply(multiRange: MultiRange): Bits = {
      multiRange.ranges.reverse.map[Bits](range => original(range)).reduce(_ ## _)
    }
  }
}
