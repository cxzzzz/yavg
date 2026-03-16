package yavg.test

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgCoreParam
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.emu.CoreEmulator
import yavg.test.cases.{InstrDirectedCases, InstrRandomCases, KernelCases, TestInfra}
import yavg.test.runner._

class CoreCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = new CoreRunner(hw, emu) {}
    val supported = runner.supportedInstrs
    val cases = InstrDirectedCases.all(cp).filter(tc => TestInfra.canRun(tc.program, supported))
    runner.run(cases)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = new CoreRunner(hw, emu) {}
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8)))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = new CoreRunner(hw, emu) {}
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = new CoreRunner(hw, emu) {}
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen * 2)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = new CoreRunner(hw, emu) {}
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("transposeKernel"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreRunner(hw, emu) {}.run(KernelCases.find("transpose").get)
  }

}
