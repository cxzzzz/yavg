package yavg.test

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgCoreParam
import yavg.emu.CoreEmulator
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.test.cases.{InstrDirectedCases, InstrRandomCases, KernelCases}
import yavg.test.runner._

class CoreCases extends AnyFlatSpec with Matchers {
  private val coreCheckers = Seq(TraceChecker, RegfileChecker, ScheduleChecker)
  private val defaultCp = YavgCoreParam()
  private lazy val defaultRunner = SimRunner(
    YavgCore.default(defaultCp),
    new CoreEmulator(new YavgCoreContext(defaultCp)),
    CoreTarget,
    checkers = coreCheckers
  )

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val supported = defaultRunner.supportedInstrs
    val cases = InstrDirectedCases.all(defaultCp).filter(_.program.canRun(supported))
    defaultRunner.run(cases)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val cases = InstrRandomCases.all(defaultCp, defaultRunner.supportedInstrs)
    defaultRunner.run(cases)
  }

  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8)))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = SimRunner(hw, emu, CoreTarget, checkers = coreCheckers, workspaceName = Some("YavgCore_entryScoreboard"))
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  for (tc <- KernelCases.all) {
    s"${tc.name} kernel" should "sim pass" taggedAs (
      new Tag(s"${tc.name}Kernel"),
    ) in {
      defaultRunner.run(tc)
    }
  }

}
