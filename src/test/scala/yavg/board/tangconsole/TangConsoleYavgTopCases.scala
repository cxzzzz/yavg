package yavg.board.tangconsole

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.lib.bus.misc.SizeMapping
import yavg.emu.TopEmulator
import yavg.isa.Yavg.ADDI
import yavg.isa.YavgTopContext
import yavg.rtl.board.tangconsole.TangConsoleYavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases.{Program, TestCase, TestInfra}
import yavg.test.runner.{SimRunner, TangConsoleTarget}
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}

class TangConsoleYavgTopCases extends AnyFlatSpec with Matchers {
  private def tangConsoleParam: YavgTopParam = {
    val cp = YavgCoreParam(threadNumPerWarp = 4, warpNum = 4)
    YavgTopParam(
      socketParam = YavgSocketParam(
        coreParam = cp,
        sharedMemMap = SizeMapping(0x8000_0000L, 16 KiB)
      ),
      globalMemMap = SizeMapping(0x9000_0000L, 64 KiB),
      localMemMap = SizeMapping(0x8800_0000L, 64 KiB),
      romMemMap = SizeMapping(0x0000_0000L, 32 KiB),
      defaultFreq = 6 MHz
    )
  }

  "TangConsoleYavgTop UART loader" should "load and run tiny exit smoke" in {
    val tp = tangConsoleParam
    def hw = new TangConsoleYavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val test = TestCase(
      name = "tiny_exit",
      description = "Load a tiny program, start warp 0, execute one ADDI, then exit",
      program = Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1),
        TestInfra.exit
      )
    )

    SimRunner(hw, emu, TangConsoleTarget).run(test)
  }
}
