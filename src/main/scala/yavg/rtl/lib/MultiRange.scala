package yavg.rtl.lib

import spinal.core._

case class MultiRange(val ranges: Seq[Range]) {
  ranges.foreach(range => assert(range.step == 1))
  //if(ranges.size > 1) {
  //  assert(ranges.map(_.start).sliding(2).forall { case Seq(a, b) => a < b })
  //}

  def getWidth: Int = ranges.map(_.length).sum
}

object MultiRange {

  def apply(head: Range, tail: Range*): MultiRange = new MultiRange(head +: tail)

  implicit class BitMultiRangeExt(val original: Bits) {
    def apply(multiRange: MultiRange): Bits = {
      multiRange.ranges.reverse.map[Bits](range => original(range)).reduce(_ ## _)
    }
  }

  def encode(multiRange: MultiRange, value: BigInt): BigInt = {
    val startIdxs = multiRange.ranges.map(_.length).scanLeft(0)(_ + _)
    var encodedValue: BigInt = 0
    for (i <- multiRange.ranges.indices) {
      encodedValue = encodedValue | ((value >> startIdxs(i)) & ((BigInt(1) << multiRange.ranges(i).length) - 1)) << multiRange.ranges(i).start
    }
    encodedValue
  }

  def decode(multiRange: MultiRange, value: BigInt): BigInt = {
    val startIdxs = multiRange.ranges.map(_.length).scanLeft(0)(_ + _)
    var decodedValue: BigInt = 0
    for ((range ,i) <- multiRange.ranges.zipWithIndex){
      val maskedValue = (value >> range.start) & ((BigInt(1) << range.length) - 1)
      decodedValue = decodedValue | (maskedValue << startIdxs(i))
    }
    decodedValue
  }
}
