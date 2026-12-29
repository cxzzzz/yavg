package yavg.rtl.core.issue

import spinal.core._
import spinal.lib.StreamFifo
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin

/** Capability service exposing per-warp instruction buffer depth and dequeue events.
  *
  * `depth == 0` disables credit gating in consumers; when `depth > 0`,
  * `popFireMask(w)` is a 1-cycle pulse asserted whenever warp `w` pops from its buffer.
  */
trait InstrBufferService {
  def depth: Int
  def popFireMask: Bits
  def popFire(warpId: Int): Bool = popFireMask(warpId)
}

class InstrBufferPlugin(cp: YavgCoreParam, override val depth: Int = 2)
    extends FiberPlugin
    with PipelineService
    with InstrBufferService {

  require(
    depth >= 0,
    s"InstrBufferPlugin depth must be non-negative, got $depth"
  )

  override def headNodes: Seq[Node] = logic.inNodes
  override def tailNodes: Seq[Node] = logic.outNodes
  override def popFireMask: Bits = pre.popFireMask

  val pre = during setup new Area {
    val popFireMask = Bits(cp.warpNum bits)
  }

  val logic = during build new Area {
    val inNodes = Seq.tabulate(cp.warpNum)(w => Node().setPartialName(s"in_$w"))
    val outNodes =
      Seq.tabulate(cp.warpNum)(w => Node().setPartialName(s"out_$w"))
    val fifoGen = (d: Int, t: HardType[Bits]) =>
      new StreamFifo(t, d, withAsyncRead = true, withBypass = false, forFMax = true, useVec = d <= 8)

    for (w <- 0 until cp.warpNum) {
      inNodes(w) >> FifoL(depth, Some(fifoGen)) >> outNodes(w)
      // Delay credit return by 1 cycle to decouple SchedulePlugin from scoreboard hazard logic.
      pre.popFireMask(w) := RegNext(outNodes(w).isFiring) init False
    }
  }
}
