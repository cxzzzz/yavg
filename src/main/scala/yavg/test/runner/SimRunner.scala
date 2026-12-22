package yavg.test.runner

import scribe._
import scribe.message.LoggableMessage
import scribe.modify.LogModifier
import spinal.core.{ClockDomain, Component, Data, FixedFrequency}
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.sim.{SimManagerContext, SimThread}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.isa.Instruction
import yavg.rtl.core.{BusyService, YavgCore}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.test.cases.{Program, TestCase}
import yavg.test.profile.{ProfileTap, Topology}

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

/** Unified simulation verification runner.
  *
  * Holds a compiled DUT (`compiledHw`), allowing cheap
  * `.copy(target = ..., checkers = ...)` derived runners that reuse the exact
  * same compiled Verilator model without recompiling.
  */
case class SimRunner[T <: Component](
    compiledHw: SimCompiled[T],
    emu: CoreEmulator,
    target: SimTarget[T],
    checkers: Seq[SimChecker]
) extends AnyLogging {

  val supportedInstrs: Seq[Instruction] =
    target
      .coresOf(compiledHw.dut)
      .flatMap(_.host.list[ExecutePlugin].flatMap(_.instrs))

  private lazy val platformWorkDir: File = {
    val dir = compiledHw.compiledPath
    target
      .platformConfigOf(compiledHw.dut)
      .writeTo(dir.toPath.resolve("platform"), compiledHw.dut.definitionName)
    dir
  }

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
    program.data.foreach { case (addr, data) =>
      emuMem.write(addr, data)
    }
    program.code.foreach { case (addr, instrs) =>
      emuMem.writeInstrs(addr, instrs)
    }
    emu.run(program.startupPC)
  }

  private def forkHaltWatcher(
      cd: ClockDomain,
      cores: Seq[YavgCore],
      tailCycles: Int
  ): SimThread = fork {
    val schs = cores.map(_.host[ScheduleService])
    val busys = cores.flatMap(_.host.get[BusyService])
    cd.waitSamplingWhere(
      schs.exists(_.getWarpStatusIf.activeWarps.toBooleans.exists(identity))
    )
    cd.waitSamplingWhere(
      !schs.exists(_.getWarpStatusIf.activeWarps.toBooleans.exists(identity)) &&
        !busys.exists(_.getBusy.toBoolean)
    )
    cd.waitSampling(tailCycles)
    this.logger.info("sim end")
    simSuccess()
  }

  private def formatCoreStatus(cores: Seq[YavgCore]): String =
    cores.zipWithIndex
      .map { case (core, idx) =>
        val ws = core.host[ScheduleService].getWarpStatusIf
        val pcs = ws.warpPCs.map(p => f"0x${p.toBigInt}%x").mkString(",")
        val busyStr = core.host.get[BusyService].map(b => s", busy=${b.getBusy.toBoolean}").getOrElse("")
        s"core$idx(activeWarps=0x${ws.activeWarps.toBigInt.toString(16)}$busyStr, pcs=[$pcs])"
      }
      .mkString("; ")

  private def withSimLogging[A](body: => A): A = {
    scribe.Logger.root.withModifier(SimLoggerModifier).replace()
    try {
      body
    } finally {
      scribe.Logger.resetRoot()
    }
  }

  private def doSim(tc: TestCase): Unit = {
    val program = tc.programFor(platformWorkDir)

    // 1. Run golden software emulator
    runReferenceEmu(program)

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
        val verifiers = checkers.map(
          _.start(
            emu,
            cores,
            msg => {
              failed = true
              simFailure(msg)
            }
          )
        )

        // Phase 3: Load program & attach peripheral responders
        handle.load(program)

        // Phase 4: Arm halt watcher before launching kernel
        val done = forkHaltWatcher(cd, cores, target.tailCycles)

        // Phase 5: Launch kernel & arm cycle-budget timeout
        handle.start(program.startupPC)
        kernelStartTime = simTime()
        SimTimeout(timeoutDuration)

        // Phase 6: Unified end-of-simulation verification
        onSimEnd {
          val timedOut =
            kernelStartTime != 0 && simTime() - kernelStartTime >= timeoutDuration
          if (timedOut) {
            simFailure(
              s"timeout after ${simTime()} (${formatCoreStatus(cores)})"
            )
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
  private def readEnv(name: String): Option[String] =
    sys.env.get(name).map(_.trim.toLowerCase).filter(_.nonEmpty)

  private def parseWaveFormat(waveFormat: Option[String]): String = {
    val fmt = waveFormat
      .map(_.trim.toLowerCase)
      .filter(_.nonEmpty)
      .orElse(readEnv("YAVG_WAVE"))
      .getOrElse("none")
    require(
      fmt == "none" || fmt == "fst" || fmt == "vcd",
      s"Unsupported wave format '$fmt' (expected: none, fst, vcd)"
    )
    fmt
  }

  private def parseProfileOnly(profileOnly: Option[Boolean]): Boolean =
    profileOnly.getOrElse {
      readEnv("YAVG_PROFILE_ONLY") match {
        case None | Some("0") => false
        case Some("1")        => true
        case Some(other)      =>
          throw new IllegalArgumentException(
            s"Unsupported YAVG_PROFILE_ONLY='$other' (expected: 0 or 1)"
          )
      }
    }

  def apply[T <: Component](
      hwGen: => T,
      target: SimTarget[T],
      checkers: Seq[SimChecker] = Seq(TraceChecker),
      workspaceName: Option[String] = None,
      waveFormat: Option[String] = None,
      profileOnly: Option[Boolean] = None
  ): SimRunner[T] = {
    val fmt = parseWaveFormat(waveFormat)
    var cfg = (fmt match {
      case "fst"  => SpinalSimConfig().withFstWave
      case "vcd"  => SpinalSimConfig().withVcdWave
      case "none" => SpinalSimConfig()
    }).withPluginHierarchy()
    target.clockFrequency.foreach { freq =>
      cfg = cfg.withConfig(
        cfg._spinalConfig.copy(defaultClockDomainFrequency = FixedFrequency(freq))
      )
    }

    val useProfileOnly = parseProfileOnly(profileOnly) && fmt != "none"
    workspaceName.foreach(name => cfg = cfg.workspaceName(name))
    if (useProfileOnly) {
      val vlt = ProfileTap.writeVlt(new File(cfg._workspacePath, "profile.vlt"))
      cfg = cfg.addSimulatorFlag(
        "\"" + vlt.getAbsolutePath.replace("\\", "/") + "\""
      )
    }
    var profileTap: Option[ProfileTap] = None

    val compiledHw = cfg.compile {
      val hw = hwGen
      Fiber.patch {
        target.coresOf(hw).foreach { core =>
          core.host[RegfileService].setRegfileSimPublic()
          core.host[ScheduleService].getWarpStatusIf.simPublic()
        }
        target.patchDut(hw)
      }
      Fiber.check {
        target.coresOf(hw).foreach { core =>
          core.host.get[BusyService].foreach(_.getBusy.simPublic())
        }
        if (useProfileOnly) {
          profileTap = Some(
            ProfileTap.attach(hw, target.coresOf(hw), target.clockDomainOf(hw))
          )
        }
      }
      hw
    }
    val pathOf: Data => Option[String] =
      profileTap.fold[Data => Option[String]](Topology.defaultPathOf)(_.pathOf)
    val workDir = compiledHw.compiledPath
    Topology
      .extract(
        compiledHw.dut,
        target.coresOf(compiledHw.dut),
        target.clockDomainOf(compiledHw.dut),
        pathOf = pathOf
      )
      .writeTo(new File(workDir, "topology.json"))
    new SimRunner(compiledHw, target.createEmulator(compiledHw.dut), target, checkers)
  }
}
