package yavg.test.runner

import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases.Program

/** Simulation target for a standalone YavgCore with software-backed BMB responders. */
object CoreTarget extends SimTarget[YavgCore] {
  override def coresOf(dut: YavgCore): Seq[YavgCore] = Seq(dut)
  override def clockPeriod: Long = 10L

  override def open(dut: YavgCore): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin()

    override def reset(): Unit = {
      dut.host[ScheduleService].baseDcrsIf.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)

      BmbSimResponder.attach(dut[FetchService].memIf, cd, mem)
      for (bus <- dut[LoadStoreService].memIf) {
        BmbSimResponder.attach(bus, cd, mem)
      }
    }

    override def start(startupPC: Long): Unit = {
      val baseDcrs = dut.host[ScheduleService].baseDcrsIf
      cd.waitSampling(10)
      baseDcrs.valid #= true
      baseDcrs.startupPC #= startupPC
      cd.waitSamplingWhere(baseDcrs.ready.toBoolean)
      baseDcrs.valid #= false
    }
  }
}
