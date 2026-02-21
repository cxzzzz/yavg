package yavg.test.singlekernel

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgCoreParam
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.sim.CoreSimulator
import yavg.test.singlekernel.core.{CoreBinTestbench, CoreSingleInstrTestbench}

class CoreCases extends AnyFlatSpec with Matchers {

  "default config" should "sim pass" taggedAs(
    new Tag("defaultConfig"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def sim = new CoreSimulator(new YavgCoreContext(cp))

    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "default config transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
    ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def sim = new CoreSimulator(new YavgCoreContext(cp))

    new CoreBinTestbench(hw, sim).withBinFile(
      "src/test/c/kernel/transpose/build/transpose.bin", 0
    ).run(10_000_000)
  }


  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8)))
    def sim = new CoreSimulator(new YavgCoreContext(cp))

    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def sim = new CoreSimulator(new YavgCoreContext(cp))
    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
    ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen*2)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def sim = new CoreSimulator(new YavgCoreContext(cp))
    new CoreSingleInstrTestbench(hw, sim).run(10_000_000)
  }

}
