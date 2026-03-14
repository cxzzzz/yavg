package yavg.test.kernel

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.{YavgCoreParam, YavgTopParam}
import yavg.ctx.mem.MemPlugin
import yavg.isa.{Instruction, YavgCoreContext, YavgTopContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.emu.CoreEmulator

class CoreCases extends AnyFlatSpec with Matchers {

  "default config" should "sim pass" taggedAs(
    new Tag("defaultConfig"),
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreSingleInstrKernelTestbench(hw, emu).run(10_000_000)
  }

  //TODO: uart not correct in core test
  /*
  "default config transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
    ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp)

    def emuCtx = new YavgTopContext(YavgTopParam())
    def emu = new CoreEmulator(emuCtx)

    new CoreBinKernelTestbench(hw, emu).withBinFile(
      "src/test/c/kernel/transpose/build/transpose.bin", 0
    ).run(10_000_000)
  }*/


  "entry-based warp scoreboard" should "sim pass" taggedAs(
    new Tag("entryBasedWarpScoreboard")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8)))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    new CoreSingleInstrKernelTestbench(hw, emu).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))
    new CoreSingleInstrKernelTestbench(hw, emu).run(10_000_000)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
    ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen*2)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))
    new CoreSingleInstrKernelTestbench(hw, emu).run(10_000_000)
  }

}
