package yavg.test.kernel.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgSocketParam
import yavg.isa.YavgCoreContext
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.emu.CoreEmulator
import yavg.test.kernel._
import yavg.test.kernel.base._
import yavg.test.kernel.base.TestInfra._

class SocketCases extends AnyFlatSpec with Matchers {

  "directed instr tests" should "sim pass" taggedAs(
    new Tag("directedInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    new SocketInstrDirectedTestbench(hw, emu).run(10_000_000)
  }

  "random instr tests" should "sim pass" taggedAs(
    new Tag("randomInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    new SocketInstrRandomTestbench(hw, emu).run(10_000_000)
  }

  "sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val smBase = sp.sharedMemMap.base
    val smSize = sp.sharedMemMap.size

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

    new SocketFuncDirectedTestbench(hw, emu).run(tc, 1_000_000)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    new SocketBinKernelTestbench(hw, emu).run(
      yavg.test.kernel.base.BinCases.find("transpose").get
    )
  }

}
