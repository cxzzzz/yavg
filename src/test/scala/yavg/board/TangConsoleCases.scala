package yavg.board

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.test.cases._
import yavg.test.runner._

class TangConsoleCases extends AnyFlatSpec with Matchers {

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
    jtagRunner.run(FuncDirectedCases.jtagSmoke)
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
