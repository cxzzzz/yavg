package yavg.rtl.lib

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt, Stream}

class SlotPool(val depth: Int) extends Area {
  require(depth >= 2, s"SlotPool depth must be at least 2, got $depth")

  val idxWidth = log2Up(depth)

  private val usedNext = Bits(depth bits)
  val used = RegNext(usedNext) init 0
  // Pre-register next free slot/availability so alloc consumers start from pure FFs instead of a priority encoder.
  val freeIdx = RegNext(OHToUInt(OHMasking.first(~usedNext))) init 0
  private val hasFree = RegNext(~usedNext.andR) init True
  usedNext := used

  val isFull = !hasFree
  val isEmpty = used === 0

  def isUsed(idx: UInt): Bool = used(idx)

  val alloc = Stream(UInt(idxWidth bits))
  alloc.valid := hasFree
  alloc.payload := freeIdx
  when(alloc.fire) {
    usedNext(freeIdx) := True
  }

  def free(idx: UInt): Unit = {
    assert(used(idx), "SlotPool freeing unused slot")
    usedNext(idx) := False
  }
}

object SlotPool {
  def apply(depth: Int): SlotPool = new SlotPool(depth)
}
