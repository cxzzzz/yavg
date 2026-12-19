package yavg.top

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgTopParam
import yavg.emu.TopEmulator
import yavg.isa.Yavg.{ADDI, LW}
import yavg.isa.YavgTopContext
import yavg.rtl.YavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases._
import yavg.test.runner._

class TopCases extends AnyFlatSpec with Matchers {
  private val defaultTp = new YavgTopParam()
  private lazy val defaultRunner = SimRunner(
    new YavgTop(defaultTp, YavgCore.default),
    new TopEmulator(new YavgTopContext(defaultTp)),
    JtagTopTarget(JtagTopTarget.LoadMode.Backdoor)
  )
  private lazy val jtagRunner =
    defaultRunner.copy(target = JtagTopTarget(JtagTopTarget.LoadMode.Jtag))

  "jtag loader smoke" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("jtagLoader"),
  ) in {
    val smokeCase = TestCase(
      name = "jtag_loader_smoke",
      description = "Load code and data over JTAG with readback verification",
      program = Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x20),
          LW().RS1(1).RD(2).IMM(0),
          ADDI().RS1(2).RD(3).IMM(1),
          Asm.EXIT()
        )
        .dataAt(0x20L, Array(0x78, 0x56, 0x34, 0x12))
    )
    jtagRunner.run(smokeCase)
  }

  "mem access all regions" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("memAccess"),
  ) in {
    defaultRunner.run(FuncDirectedCases.memAccess(defaultTp))
  }

  for (tc <- KernelCases.all) {
    s"${tc.name} kernel" should "sim pass" taggedAs (
      new Tag("defaultConfig"), new Tag(s"${tc.name}Kernel"),
    ) in {
      defaultRunner.run(tc)
    }
  }

}
