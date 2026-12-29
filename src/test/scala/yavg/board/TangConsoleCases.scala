package yavg.board

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.isa.Yavg.{ADDI, LW}
import yavg.test.cases._
import yavg.test.runner._

class TangConsoleCases extends AnyFlatSpec with Matchers {

  private val jtagSmokeCase = TestCase(
    name = "jtag_ddr3_smoke",
    description = "Load code and data over JTAG through BmbToGowinDdr3Bridge into GowinDdr3SimModel",
    program = Program.empty
      .codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x20),
        LW().RS1(1).RD(2).IMM(0),
        ADDI().RS1(2).RD(3).IMM(1),
        Asm.EXIT()
      )
      .dataAt(0x20L, Array(0x78, 0x56, 0x34, 0x12))
  )

  private val kernelTarget = TangConsoleTarget(SocTarget.LoadMode.Backdoor)

  private lazy val defaultRunner = SimRunner(
    new TangConsoleSimTop(),
    kernelTarget,
    checkers = Seq(ScheduleChecker, kernelTarget.resultChecker),
    workspaceName = Some("TangConsoleSimTop")
  )

  private lazy val jtagRunner =
    defaultRunner.copy(
      target = TangConsoleTarget(SocTarget.LoadMode.Jtag),
      checkers = Seq(TraceChecker)
    )

  "tang console jtag ddr3 smoke" should "sim pass" taggedAs (
    new Tag("tang"),
    new Tag("jtagLoader")
  ) in {
    jtagRunner.run(jtagSmokeCase)
  }

  for (tc <- KernelCases.all) {
    s"${tc.name} kernel (tang ddr3)" should "sim pass" taggedAs (
      new Tag("tang"),
      new Tag("kernel"),
      new Tag(s"${tc.name}Kernel")
    ) in {
      defaultRunner.run(tc)
    }
  }
}
