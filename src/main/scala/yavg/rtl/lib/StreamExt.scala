package yavg.rtl.lib

import spinal.core._
import spinal.lib._

object StreamExt {
  implicit class StreamDecoupleExt[T <: Data](val self: Stream[T]) extends AnyVal {
    /** 2-entry register ring FIFO (1-cycle latency, full throughput) that isolates both
      * valid/payload and ready paths while keeping pop.ready off wide data FF clock enables.
      */
    def decouple(): Stream[T] =
      self.queueOfReg(size = 2, latency = 1, forFMax = true)
  }
}
