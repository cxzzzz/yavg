package yavg.top

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgTopParam
import yavg.emu.TopEmulator
import yavg.isa.YavgTopContext
import yavg.rtl.YavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases._
import yavg.test.runner._

class TopCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val runner = new TopRunner(hw, emu) {}
    val cases = InstrDirectedCases.all(tp.socketParam.coreParam).filter(tc =>
      TestInfra.canRun(tc.program, runner.supportedInstrs)
    )
    runner.run(cases)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val runner = new TopRunner(hw, emu) {}
    val cases = InstrRandomCases.all(tp.socketParam.coreParam, runner.supportedInstrs)
    runner.run(cases)
  }

  "mem access all regions" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("memAccess"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopRunner(hw, emu) {}.run(FuncDirectedCases.memAccess(tp))
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopRunner(hw, emu) {}.run(KernelCases.find("transpose").get)
  }

  "vectorAdd kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("vectorAddKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopRunner(hw, emu) {}.run(KernelCases.find("vectorAdd").get)
  }

  "sharedMemoryReduction kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemoryReductionKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopRunner(hw, emu) {}.run(KernelCases.find("sharedMemReduction").get)
  }

  "divergentControlFlow kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("divergentControlFlowKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopRunner(hw, emu) {}.run(KernelCases.find("divergentControlFlow").get)
  }

}
