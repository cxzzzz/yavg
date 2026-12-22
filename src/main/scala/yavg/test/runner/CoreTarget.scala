package yavg.test.runner

import scala.collection.concurrent.TrieMap

import spinal.core.sim._
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.soc.{SocPlatformConfig, YavgSoc}
import yavg.test.cases.Program

/** Simulation target for a standalone YavgCore with software-backed BMB/SimdBus responders. */
object CoreTarget extends SimTarget[YavgCore] {
  private val refSocCache = TrieMap[YavgCoreParam, YavgSoc]()
  private def refSocOf(dut: YavgCore): YavgSoc =
    refSocCache.getOrElseUpdate(
      dut.cp,
      YavgSoc.inspect(YavgSoc.default(YavgSocketParam(coreParam = dut.cp)))
    )

  override def coresOf(dut: YavgCore): Seq[YavgCore] = Seq(dut)
  override def clockPeriod: Long = 10L
  override def platformConfigOf(dut: YavgCore): SocPlatformConfig =
    refSocOf(dut).platformConfig
  override def createEmulator(dut: YavgCore): CoreEmulator =
    new CoreEmulator(new YavgCoreContext(dut.cp, refSocOf(dut).mmioModels))

  override def open(dut: YavgCore): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin(refSocOf(dut).mmioModels)

    override def reset(): Unit = {
      dut.host[ScheduleService].baseDcrsIf.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)

      BmbSimResponder.attach(dut[FetchService].memIf, cd, mem)
      SimdBusSimResponder.attach(dut[LoadStoreService].memIf, cd, mem)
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
