package yavg.test.runner

import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

/** Simulation target for YavgSocket with software-backed BMB responders on mem and mmio. */
object SocketTarget extends SimTarget[YavgSocket] {
  override def coresOf(dut: YavgSocket): Seq[YavgCore] = dut.cores
  override def clockPeriod: Long = 10L

  override def open(dut: YavgSocket): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin()

    override def reset(): Unit = {
      dut.io.baseDcrs.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)
      BmbSimResponder.attach(dut.io.mem, cd, mem)
      BmbSimResponder.attach(dut.io.mmio, cd, mem)
    }

    override def start(startupPC: Long): Unit = {
      cd.waitSampling(10)
      dut.io.baseDcrs.valid #= true
      dut.io.baseDcrs.startupPC #= startupPC
      cd.waitSamplingWhere(dut.io.baseDcrs.ready.toBoolean)
      dut.io.baseDcrs.valid #= false
    }
  }
}
