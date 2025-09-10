package yavg.test.core

import scribe.Level
import spinal.core.SpinalConfig
import spinal.core.sim._
import yavg.emu.{DCacheEmu, ICacheEmu}
import yavg.isa.VortexSimContext
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.LoadStorePlugin
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.misc.BusyService
import yavg.sim.{CoreSimulator, SimContext, WarpSimulator}

abstract class VortexCoreTestbenchBase(coreGen: =>VortexCore, golden: CoreSimulator[VortexSimContext]) {

  val iCache = golden.ctx.iCache
  val dCache = new DCacheEmu()

  var startupPC = 0L
  def setStartupPC(pc:Long):this.type = {
    this.startupPC = pc
    this.golden.setStartupPC(pc)
    this
  }

  lazy val compiledCore = SpinalSimConfig().withConfig(SpinalConfig(nameWhenByFile = false, genLineComments = true)).withVcdWave.compile{
    val core = coreGen
    golden.ctx.schedule.setupCheck(core.host[ScheduleService])
    golden.ctx.regfile.setupCheck(core.host[RegfileService])
    core
  }

  def doSim(timeout:Long = 1000, name:String = ""): Unit = {
    val oldLogger = scribe.Logger.get(scribe.Logger.RootId)
    scribe.Logger.root.withModifier(SimLoggerModifier).replace()

    compiledCore.doSim( name) { dut =>

      golden.run()

      val cd = dut.clockDomain

      SimTimeout(timeout)
      dut.clockDomain.forkStimulus(10)

      iCache.doSim(dut.host[FetchService].getICacheIf)(cd)
      dCache.doSim(dut.host[LoadStorePlugin].logic.memIf)(cd)
      dut.host[ScheduleService].getBaseDcrsIf.startupPC #= startupPC

      val busyMonitor = fork {
        cd.waitSamplingWhere(dut.host[BusyService].getBusy.toBoolean)
        cd.waitSamplingWhere(!dut.host[BusyService].getBusy.toBoolean)
        cd.waitSampling(5)
        simSuccess()
      }

      busyMonitor.join()

      onSimEnd{
        scribe.info("start check")
        golden.ctx.schedule.check()
        golden.ctx.regfile.check()
      }
    }
    oldLogger.get.replace()
  }
}
