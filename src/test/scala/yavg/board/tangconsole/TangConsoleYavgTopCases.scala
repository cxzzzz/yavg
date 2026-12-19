package yavg.board.tangconsole

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import yavg.YavgTopParam
import yavg.emu.TopEmulator
import yavg.isa.Yavg.ADDI
import yavg.isa.YavgTopContext
import yavg.rtl.board.tangconsole.TangConsoleYavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases.{Asm, Program, TestCase}
import yavg.test.runner.{SimRunner, TangConsoleTarget}

class TangConsoleYavgTopCases extends AnyFlatSpec with Matchers {
  private def tangConsoleParam: YavgTopParam =
    TangConsoleYavgTop.defaultParam.copy(defaultFreq = 6 MHz)

  "TangConsoleYavgTop UART loader" should "load and run tiny exit smoke" in {
    val tp = tangConsoleParam
    def hw = new TangConsoleYavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val test = TestCase(
      name = "tiny_exit",
      description = "Load a tiny program, start warp 0, execute one ADDI, then exit",
      program = Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1),
        Asm.EXIT()
      )
    )

    SimRunner(hw, emu, TangConsoleTarget).run(test)
  }
}
