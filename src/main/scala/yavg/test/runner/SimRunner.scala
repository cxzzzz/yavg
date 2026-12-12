package yavg.test.runner

import scribe._
import scribe.message.LoggableMessage
import scribe.modify.LogModifier
import spinal.core.{ClockDomain, Component}
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.sim.{SimManagerContext, SimThread}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.isa.Instruction
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases.{Program, TestCase}
import yavg.test.profile.Topology

import java.io.File

object SimLoggerModifier extends LogModifier {
  override def priority: Priority = Priority.High

  override def apply(record: LogRecord): Option[LogRecord] = {
    val newMessages = if (SimManagerContext.current != null) {
      LoggableMessage.string2Message(s"[$simTime]\t") +: record.messages
    } else {
      record.messages
    }
    Some(record.copy(level = record.level, messages = newMessages))
  }

  override def id: String = "PrefixModifier"
  override def withId(id: String): LogModifier = ???
}

/**
 * Unified simulation verification runner.
 *
 * Holds a compiled DUT (`compiledHw`), allowing cheap `.copy(target = ..., checkers = ...)`
 * derived runners that reuse the exact same compiled Verilator model without recompiling.
 */
case class SimRunner[T <: Component](
  compiledHw: SimCompiled[T],
  emu: CoreEmulator,
  target: SimTarget[T],
  checkers: Seq[SimChecker]
) extends AnyLogging {

  val supportedInstrs: Seq[Instruction] =
    target.coresOf(compiledHw.dut).flatMap(_.host.list[ExecutePlugin].flatMap(_.instrs))

  /** Run a single TestCase. */
  def run(tc: TestCase): Unit = {
    logger.info(s"Running: ${tc.name}")
    logger.info(s"  ${tc.description}")
    doSim(tc)
  }

  /** Run multiple TestCases sequentially. */
  def run(cases: List[TestCase]): Unit = cases.foreach(run)

  private def runReferenceEmu(program: Program): Unit = {
    val emuMem = emu.ctx.host[MemPlugin]
    emu.reset()
    emuMem.addSupportedInstrs(supportedInstrs)
    program.code.foreach { case (addr, instrs) =>
      emuMem.writeInstrs(addr, instrs)
    }
    program.data.foreach { case (addr, data) =>
      emuMem.write(addr, data)
    }
    emu.run(program.startupPC)
  }

  private def forkHaltWatcher(
    cd: ClockDomain,
    cores: Seq[YavgCore],
    tailCycles: Int
  ): SimThread = fork {
    val schs = cores.map(_.host[ScheduleService])
    cd.waitSamplingWhere(schs.exists(_.getWarpStatusIf.activeWarps.toBooleans.exists(identity)))
    cd.waitSamplingWhere(!schs.exists(_.getWarpStatusIf.activeWarps.toBooleans.exists(identity)))
    cd.waitSampling(tailCycles)
    this.logger.info("sim end")
    simSuccess()
  }

  private def formatCoreStatus(cores: Seq[YavgCore]): String =
    cores.zipWithIndex.map { case (core, idx) =>
      val ws = core.host[ScheduleService].getWarpStatusIf
      val pcs = ws.warpPCs.map(p => f"0x${p.toBigInt}%x").mkString(",")
      s"core$idx(activeWarps=0x${ws.activeWarps.toBigInt.toString(16)}, pcs=[$pcs])"
    }.mkString("; ")

  private def withSimLogging[A](body: => A): A = {
    scribe.Logger.root.withModifier(SimLoggerModifier).replace()
    try {
      body
    } finally {
      scribe.Logger.resetRoot()
    }
  }

  private def doSim(tc: TestCase): Unit = {
    // 1. Run golden software emulator
    runReferenceEmu(tc.program)

    // 2. Run hardware simulation through the invariant 6-phase lifecycle
    compiledHw.doSim(tc.name) { dut =>
      withSimLogging {
        val cores = target.coresOf(dut)
        val cd = target.clockDomainOf(dut)
        val handle = target.open(dut)
        val timeoutDuration = tc.maxCycles * target.clockPeriod
        var failed = false
        var kernelStartTime = 0L

        // Phase 1: Boot clock & reset target
        handle.reset()

        // Phase 2: Attach online checkers
        val verifiers = checkers.map(_.start(emu, cores, msg => {
          failed = true
          simFailure(msg)
        }))

        // Phase 3: Load program & attach peripheral responders
        handle.load(tc.program)

        // Phase 4: Arm halt watcher before launching kernel
        val done = forkHaltWatcher(cd, cores, target.tailCycles)

        // Phase 5: Launch kernel & arm cycle-budget timeout
        handle.start(tc.program.startupPC)
        kernelStartTime = simTime()
        SimTimeout(timeoutDuration)

        // Phase 6: Unified end-of-simulation verification
        onSimEnd {
          val timedOut = kernelStartTime != 0 && simTime() - kernelStartTime >= timeoutDuration
          if (timedOut) {
            simFailure(s"timeout after ${simTime()} (${formatCoreStatus(cores)})")
          }
          if (!timedOut && !failed) {
            verifiers.foreach(_())
          }
        }

        done.join()
      }
    }
  }
}

object SimRunner {
  def simConfig: SpinalSimConfig = {
    val waveMode = sys.props.get("yavg.wave")
      .orElse(sys.env.get("YAVG_WAVE"))
      .map(_.trim.toLowerCase)

    waveMode match {
      case None | Some("") | Some("none") | Some("off") | Some("false") | Some("0") =>
        SpinalSimConfig()
      case Some("fst") =>
        SpinalSimConfig().withFstWave
      case Some("vcd") =>
        SpinalSimConfig().withVcdWave
      case Some(other) =>
        throw new IllegalArgumentException(
          s"Unsupported YAVG_WAVE='$other' (expected: none, fst, vcd)"
        )
    }
  }

  def apply[T <: Component](
    hwGen: => T,
    emu: CoreEmulator,
    target: SimTarget[T],
    checkers: Seq[SimChecker] = Seq(TraceChecker),
    workspaceName: Option[String] = None
  ): SimRunner[T] = {
    val cfg = workspaceName.fold(simConfig)(simConfig.workspaceName)
    val compiledHw = cfg.compile {
      val hw = hwGen
      Fiber.patch {
        target.coresOf(hw).foreach { core =>
          core.host[RegfileService].setRegfileSimPublic()
          core.host[ScheduleService].getWarpStatusIf.simPublic()
        }
        target.patchDut(hw)
      }
      hw
    }
    Topology
      .extract(
        compiledHw.dut,
        target.coresOf(compiledHw.dut),
        target.clockDomainOf(compiledHw.dut)
      )
      .writeTo(new File(compiledHw.compiledPath, "topology.json"))
    new SimRunner(compiledHw, emu, target, checkers)
  }
}
