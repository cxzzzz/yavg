package yavg.test

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgCoreParam
import yavg.emu.CoreEmulator
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.{IntDivParam, IntDivPlugin}
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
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

  "coalesced loadstore(dwidth = xlen)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = SimRunner(hw, emu, CoreTarget, checkers = coreCheckers, workspaceName = Some("YavgCore_coalescedLsu32"))
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "coalesced loadstore(dwidth = xlen*2)" should "sim pass" taggedAs(
    new Tag("coalescedLoadStore")
  ) in {
    val cp = YavgCoreParam().copy(dCacheDataWidth = YavgCoreParam().xlen * 2)
    def hw = YavgCore.default(cp).replacePlugin[LoadStoreService](new CoalescedLoadStorePlugin(cp, 8))
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = SimRunner(hw, emu, CoreTarget, checkers = coreCheckers, workspaceName = Some("YavgCore_coalescedLsu64"))
    val cases = InstrRandomCases.all(cp, runner.supportedInstrs)
    runner.run(cases)
  }

  "intdiv radix-2 baseline" should "sim pass" taggedAs(
    new Tag("intDivBaseline")
  ) in {
    val cp = YavgCoreParam()
    def hw = YavgCore.default(cp).replacePlugin[IntDivPlugin](
      new IntDivPlugin(cp, IntDivParam(radixBits = 1, stagesPerCycle = 2, skipChunkBits = 0))
    )
    def emu = new CoreEmulator(new YavgCoreContext(cp))

    val runner = SimRunner(hw, emu, CoreTarget, checkers = coreCheckers, workspaceName = Some("YavgCore_intDivRadix2"))
    val cases = InstrDirectedCases.all(cp).filter(tc => tc.name.startsWith("DIV") || tc.name.startsWith("REM"))
    runner.run(cases)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("transposeKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("transpose").get)
  }

  "vectorAdd kernel" should "sim pass" taggedAs(
    new Tag("vectorAddKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("vectorAdd").get)
  }

  "sharedMemoryReduction kernel" should "sim pass" taggedAs(
    new Tag("sharedMemoryReductionKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("sharedMemoryReduction").get)
  }

  "divergentControlFlow kernel" should "sim pass" taggedAs(
    new Tag("divergentControlFlowKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("divergentControlFlow").get)
  }

  "cppFeatures kernel" should "sim pass" taggedAs(
    new Tag("cppFeaturesKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("cppFeatures").get)
  }

  "gemm kernel" should "sim pass" taggedAs(
    new Tag("gemmKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("gemm").get)
  }

  "conv2d kernel" should "sim pass" taggedAs(
    new Tag("conv2dKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("conv2d").get)
  }

  "spmv kernel" should "sim pass" taggedAs(
    new Tag("spmvKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("spmv").get)
  }

  "mandelbrot kernel" should "sim pass" taggedAs(
    new Tag("mandelbrotKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("mandelbrot").get)
  }

  "scan kernel" should "sim pass" taggedAs(
    new Tag("scanKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("scan").get)
  }

  "bitonicSort kernel" should "sim pass" taggedAs(
    new Tag("bitonicSortKernel"),
  ) in {
    defaultRunner.run(KernelCases.find("bitonicSort").get)
  }

}
