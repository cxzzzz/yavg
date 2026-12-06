package yavg.test.runner

import scribe.AnyLogging
import spinal.core.assert
import spinal.core.sim._
import yavg.YavgCoreParam
import yavg.emu.CoreEmulator
import yavg.emu.ctx.core.{RegFilePlugin, SchedulePlugin}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.trace.{HardTrace, StreamingComparator, Trace, TraceEvent}

/**
 * Composable verification oracle attached to a live simulation.
 *
 * `start` attaches any online hooks before kernel execution begins and returns
 * a post-halt verification thunk (called only if the simulation exits cleanly).
 */
trait SimChecker {
  def start(
    emu: CoreEmulator,
    cores: Seq[YavgCore],
    onFailure: String => Unit
  ): () => Unit
}

/** Online streaming trace comparator (HardTrace vs Emulator Trace). */
object TraceChecker extends SimChecker {
  override def start(
    emu: CoreEmulator,
    cores: Seq[YavgCore],
    onFailure: String => Unit
  ): () => Unit = {
    val simTraces = emu.ctx.host.list[Trace[_ <: TraceEvent]]
    val hwTraces = cores.flatMap(_.host.list[HardTrace[_ <: TraceEvent]])
    val comparators = (simTraces zip hwTraces).map { case (simTrace, hwTrace) =>
      val comparator = new StreamingComparator[TraceEvent](
        simTrace.events.toSeq.asInstanceOf[Seq[TraceEvent]],
        8
      )
      hwTrace.clearListeners()
      hwTrace.asInstanceOf[HardTrace[TraceEvent]].subscribe { event =>
        comparator.check(event).foreach { diff =>
          onFailure(s"Trace mismatch: $diff")
        }
      }
      comparator
    }.toSeq

    cores.foreach(_.host.list[HardTrace[_]].foreach(_.record()))

    () => comparators.foreach { comparator =>
      val remaining = comparator.finish()
      assert(remaining.isEmpty, s"Unmatched reference events: ${remaining.mkString(", ")}")
    }
  }
}

/** End-of-simulation architectural register file comparison (RTL vs Emulator). */
object RegfileChecker extends AnyLogging with SimChecker {
  override def start(
    emu: CoreEmulator,
    cores: Seq[YavgCore],
    onFailure: String => Unit
  ): () => Unit = () => {
    require(cores.size == 1, s"RegfileChecker expects 1 core, got ${cores.size}")
    val cp = emu.ctx.host[YavgCoreParam]
    val hwRegfileValue = cores.head.host[RegfileService].getRegfileValue
    val simRegfile = emu.ctx.host[RegFilePlugin]

    for (warpId <- 0 until cp.warpNum) {
      for (threadId <- 0 until cp.threadNumPerWarp) {
        for (addr <- 0 until cp.gpRegisterNum) {
          val hwValue = hwRegfileValue(warpId)(threadId)(addr).toBigInt
          val swValue = simRegfile.read(warpId)(threadId)(addr)
          if (hwValue != swValue) {
            onFailure(
              s"check regfile value fail, warpId=$warpId, threadId=$threadId, addr=$addr, hwValue=$hwValue, swValue=$swValue"
            )
          }
        }
      }
    }
    this.logger.info("check regfile value pass")
  }
}

/** End-of-simulation warp/thread scheduler state comparison (RTL vs Emulator). */
object ScheduleChecker extends AnyLogging with SimChecker {
  override def start(
    emu: CoreEmulator,
    cores: Seq[YavgCore],
    onFailure: String => Unit
  ): () => Unit = () => {
    require(cores.size == 1, s"ScheduleChecker expects 1 core, got ${cores.size}")
    val cp = emu.ctx.host[YavgCoreParam]
    val hwWarpStatusIf = cores.head.host[ScheduleService].getWarpStatusIf
    val simSchedule = emu.ctx.host[SchedulePlugin]

    val hwActiveWarps = hwWarpStatusIf.activeWarps.toBigInt
    val hwWarpPCs = hwWarpStatusIf.warpPCs.map(_.toBigInt)
    for (warpId <- 0 until cp.warpNum) {
      val hwWarpActive = (((hwActiveWarps >> warpId) & 1) != 0)
      val swWarpActive = simSchedule.activeWarps(warpId).get

      if (hwWarpActive != swWarpActive) {
        onFailure(s"warp $warpId active status error, hardware: $hwWarpActive, simulator: $swWarpActive")
      }
      if (swWarpActive && hwWarpPCs(warpId) != simSchedule.warpPCs(warpId).get) {
        onFailure(s"warp $warpId pc error, hardware: ${hwWarpPCs(warpId)}, simulator: ${simSchedule.warpPCs(warpId).get}")
      }

      val hwThreadActives = hwWarpStatusIf.activeThreads(warpId).toBigInt
      for (threadId <- 0 until cp.threadNumPerWarp) {
        val hwThreadActive = ((hwThreadActives >> threadId) & 1) != 0
        val swThreadActive = simSchedule.activeThreads(warpId)(threadId).get
        if (swThreadActive != hwThreadActive) {
          onFailure(s"warp $warpId thread $threadId active status error, hardware: $hwThreadActive, simulator: $swThreadActive")
        }
      }
    }
    this.logger.info("check schedule status pass")
  }
}
