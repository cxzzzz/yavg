package yavg.top

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgTopParam
import yavg.emu.TopEmulator
import yavg.isa.YavgTopContext
import yavg.rtl.YavgTop
import yavg.rtl.core.YavgCore
import yavg.test.kernel.base.{BinCases, FuncDirectedCases}
import yavg.test.kernel._

class TopCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopInstrDirectedTestbench(hw, emu).run(10_000_000)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "mem access all regions" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("memAccess"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopFuncDirectedTestbench(hw, emu)
      .run(FuncDirectedCases.memAccess(tp), 1_000_000_000)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu)
      .run(BinCases.find("transpose").get)
  }

  "vectorAdd kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("vectorAddKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu)
      .run(BinCases.find("vectorAdd").get)
  }

  "sharedMemoryReduction kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemoryReductionKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu)
      .run(BinCases.find("sharedMemReduction").get)
  }

}
