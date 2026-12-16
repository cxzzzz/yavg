package yavg.rtl.lib

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt, Stream}

class SlotPool(val depth: Int) extends Area {
  require(depth >= 2, s"SlotPool depth must be at least 2, got $depth")

  val idxWidth: Int = log2Up(depth)
  val used: Bits = Reg(Bits(depth bits)) init 0

  val isFull: Bool = used.andR
  val isEmpty: Bool = used === 0
  val freeIdx: UInt = OHToUInt(OHMasking.first(~used))

  def isUsed(idx: UInt): Bool = used(idx)

  val alloc: Stream[UInt] = Stream(UInt(idxWidth bits))
  alloc.valid := !isFull
  alloc.payload := freeIdx
  when(alloc.fire) {
    assert(!used(freeIdx), "SlotPool allocated already-used slot")
    used(freeIdx) := True
  }

  def free(idx: UInt): Unit = {
    assert(used(idx), "SlotPool freeing unused slot")
    used(idx) := False
  }
}

object SlotPool {
  def apply(depth: Int): SlotPool = new SlotPool(depth)
}
