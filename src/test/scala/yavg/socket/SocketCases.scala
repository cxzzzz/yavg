package yavg.test.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgSocketParam
import yavg.isa.YavgCoreContext
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.emu.CoreEmulator
import yavg.test.cases._
import yavg.test.runner._

class SocketCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val runner = new SocketRunner(hw, emu) {}
    val cases = InstrDirectedCases.all(sp.coreParam).filter(tc =>
      TestInfra.canRun(tc.program, runner.supportedInstrs)
    )
    runner.run(cases)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val runner = new SocketRunner(hw, emu) {}
    val cases = InstrRandomCases.all(sp.coreParam, runner.supportedInstrs)
    runner.run(cases)
  }

  "sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val tc = TestCase(
      name = "socket_sharedMem_rw",
      description = "Socket shared memory read/write test",
      program = FuncDirectedCases.memAccess(
        new yavg.YavgTopParam().copy(
          socketParam = sp,
          globalMemMap = sp.sharedMemMap
        )
      ).program
    )

    new SocketRunner(hw, emu) {}.run(tc)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    new SocketRunner(hw, emu) {}.run(KernelCases.find("transpose").get)
  }

}
