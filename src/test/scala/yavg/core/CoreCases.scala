package yavg.test.kernel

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
import yavg.test.kernel.base.KernelCases

class CoreCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreInstrDirectedTestbench(hw, emu).run(10_000_000)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8)))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))
    new CoreInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen * 2)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))
    new CoreInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("transposeKernel"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreFuncDirectedTestbench(hw, emu).run(KernelCases.find("transpose").get, 100_000_000)
  }

}
