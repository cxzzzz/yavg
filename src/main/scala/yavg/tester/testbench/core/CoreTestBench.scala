package yavg.tester.testbench.core

import scribe.{LogRecord, Priority}
import spinal.core.sim._
import yavg.GlobalParam
import yavg.rtl.core._
import yavg.isa.Riscv32.{ADD, SUB, TMC}
import scribe.message.LoggableMessage
import scribe.modify.LogModifier
import scribe.Level
import yavg.isa.{Riscv32SimContext, Riscv32SimContextImpl}
import yavg.rtl.core.Core
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.misc.BusyService
import yavg.tester.emulator.ICacheEmu
import yavg.tester.emulator.core.{RegFileEmu, ScheduleEmu}
import yavg.tester.simulator.{CoreSimulator, WarpSimulator}
import yavg.tester.simulator.Simulator.gp

object SimLoggerModifier extends LogModifier {
  override def priority: Priority = Priority.High

  override def apply(record: LogRecord): Option[LogRecord] = {
    val newMessages = LoggableMessage.string2Message(s"[$simTime]\t") +: record.messages
    Some(record.copy(level = record.level, messages = newMessages))
  }

  override def id: String = "PrefixModifier"
  override def withId(id: String): LogModifier = ???
}


class CoreTestBench(gp:GlobalParam)(coreGen: GlobalParam => Core) {

  val ctx = new Riscv32SimContextImpl(gp)
  val golden = new CoreSimulator[Riscv32SimContext](gp, ctx, (warpId, context) => new WarpSimulator[Riscv32SimContext](warpId, context))

  val iCache = new ICacheEmu(32)
  var startupPC = 0L
  def setStartupPC(pc:Long):this.type = {
    this.startupPC = pc
    this
  }

  def doSim(): Unit = {
    scribe.Logger.root.withModifier(SimLoggerModifier).withMinimumLevel(Level.Debug).replace()
    SpinalSimConfig().withWave.compile{
      val core = coreGen(gp)
      golden.ctx.schedule.setupCheck(core.host[ScheduleService])
      golden.ctx.regfile.setupCheck(core.host[RegfileService])
      core
    }.doSim { dut =>

      val cd = dut.clockDomain

      SimTimeout(1000)
      dut.clockDomain.forkStimulus(10)

      iCache.doSim(dut.host[FetchService].getICacheIf)(cd)
      dut.host[ScheduleService].getBaseDcrsIf.startupPC #= startupPC

      val busyMonitor = fork {
        cd.waitSamplingWhere(dut.host[BusyService].getBusy.toBoolean)
        cd.waitSamplingWhere(!dut.host[BusyService].getBusy.toBoolean)
        simSuccess()
      }

      onSimEnd{
        golden.ctx.schedule.check()
        golden.ctx.regfile.check()
      }

      busyMonitor.join()
    }
    scribe.Logger.resetRoot()
  }
}

object CoreTestBench extends App {
  val gp = GlobalParam()
  val tb = new CoreTestBench(gp)(new Core(_)).setStartupPC(0)
  tb.iCache.addInstrs(
    ADD().RS1(0).RS2(0).RD(1) +:
    SUB().RS1(10).RS2(10).RD(5) +:
    TMC().RS1(5)  +: Nil ,
    0
  )
  tb.doSim()
}
