package yavg.test.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgSocketParam
import yavg.emu.CoreEmulator
import yavg.isa.YavgSocketContext
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.test.cases._
import yavg.test.runner._

class SocketCases extends AnyFlatSpec with Matchers {
  private val defaultSp = new YavgSocketParam()
  private lazy val defaultRunner = SimRunner(
    new YavgSocket(defaultSp, YavgCore.default),
    new CoreEmulator(new YavgSocketContext(defaultSp)),
    SocketTarget
  )

  "sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val tc = TestCase(
      name = "socket_sharedMem_rw",
      description = "Socket shared memory read/write test",
      program = FuncDirectedCases.memAccess(
        new yavg.YavgTopParam(socketParam = defaultSp)
      ).program
    )

    defaultRunner.run(tc)
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    defaultRunner.run(KernelCases.find("transpose").get)
  }

}
