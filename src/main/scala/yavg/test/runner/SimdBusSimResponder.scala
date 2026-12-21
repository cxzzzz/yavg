package yavg.test.runner

import spinal.core.ClockDomain
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.lib.bus.simd.SimdBus

import java.util.concurrent.LinkedBlockingQueue

/** Software-backed simulation responder for SimdBus (used by standalone CoreTarget). */
object SimdBusSimResponder {
  private case class RspItem(
      readyCycle: Long,
      source: BigInt,
      context: BigInt,
      laneMask: BigInt,
      data: IndexedSeq[BigInt]
  )

  def attach(
      bus: SimdBus,
      cd: ClockDomain,
      mem: MemPlugin,
      timing: BmbSimResponder.Timing = BmbSimResponder.Timing.Ideal
  ): Unit = {
    val p = bus.p
    val rspQueue = new LinkedBlockingQueue[RspItem]()
    @volatile var cycle = 0L

    fork {
      bus.cmd.ready #= true
      while (true) {
        bus.cmd.ready #= timing.nextCmdReady()
        cd.waitSampling()
        cycle += 1
        if (bus.cmd.valid.toBoolean && bus.cmd.ready.toBoolean) {
          val source = if (p.sourceWidth > 0) bus.cmd.source.toBigInt else BigInt(0)
          val context = if (p.contextWidth > 0) bus.cmd.context.toBigInt else BigInt(0)
          val isWrite = bus.cmd.isWrite.toBoolean
          val laneMask = bus.cmd.laneMask.toBigInt
          val rspData = IndexedSeq.tabulate(p.laneCount) { i =>
            if (((laneMask >> i) & 1) != 0) {
              val addr = bus.cmd.address(i).toLong
              if (isWrite) {
                mem.write(addr, p.byteCount, bus.cmd.data(i).toBigInt, strb = bus.cmd.mask(i).toBigInt)
                BigInt(0)
              } else {
                mem.read(addr, p.byteCount)
              }
            } else {
              BigInt(0)
            }
          }
          rspQueue.offer(RspItem(cycle + timing.nextResponseDelay(), source, context, laneMask, rspData))
        }
      }
    }

    fork {
      bus.rsp.valid #= false
      while (true) {
        val head = rspQueue.peek()
        if (head != null && cycle >= head.readyCycle) {
          bus.rsp.valid #= true
          if (p.sourceWidth > 0) bus.rsp.source #= head.source
          if (p.contextWidth > 0) bus.rsp.context #= head.context
          bus.rsp.laneMask #= head.laneMask
          for (i <- 0 until p.laneCount) {
            bus.rsp.data(i) #= head.data(i)
          }
          cd.waitSamplingWhere(bus.rsp.ready.toBoolean)
          rspQueue.poll()
          bus.rsp.valid #= false
        } else {
          bus.rsp.valid #= false
          cd.waitSampling()
        }
      }
    }
  }
}
