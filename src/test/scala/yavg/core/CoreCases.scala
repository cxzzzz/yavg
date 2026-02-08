package yavg.test.core

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.GlobalParam
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.sim.CoreSimulator

class CoreCases extends AnyFlatSpec with Matchers {

  "default config" should "sim pass" taggedAs(
    new Tag("defaultConfig")
  ) in {
    val gp = GlobalParam()
    def hw = YavgCore.default(gp)
    def sim = new CoreSimulator(new YavgCoreContext(gp))

    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val gp = GlobalParam()
    def hw = YavgCore.default(gp).replacePlugin[IssueService](new IssuePlugin(gp, new EntryBasedWarpScoreboardPlugin(gp, 8)))
    def sim = new CoreSimulator(new YavgCoreContext(gp))

    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val gp = GlobalParam().copy(dCacheDataWidth = GlobalParam().xlen)
    def hw = YavgCore.default(gp).replacePlugin[LoadStoreService[_]](new CoalescedLoadStorePlugin(gp, 8))
    def sim = new CoreSimulator(new YavgCoreContext(gp))
    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
    ) in {
    val gp = GlobalParam().copy(dCacheDataWidth = GlobalParam().xlen*2)
    def hw = YavgCore.default(gp).replacePlugin[LoadStoreService[_]](new CoalescedLoadStorePlugin(gp, 8))
    def sim = new CoreSimulator(new YavgCoreContext(gp))
    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

}
