package yavg.test.kernel.base

import scribe.AnyLogging
import yavg.YavgCoreParam
import yavg.isa.Instruction

/** Default RTL simulation timeout (cycles) */
object KernelTestbench {
  val DefaultTimeout: Long = 100_000_000_000L
}

/** Base test trait */
trait KernelTestbench extends AnyLogging {

  /** Run simulation - subclasses implement hardware simulation logic */
  def doSim(timeout: Long, name: String): Unit

  /** Entry point */
  def run(timeout: Long): Unit
}

/** Test runner - responsible for running TestCase */
trait TestRunner extends KernelTestbench {

  /** Run TestCase */
  def runCase(tc: TestCase, timeout: Long = KernelTestbench.DefaultTimeout): Unit = {
    logger.info(s"Running: ${tc.name}")
    logger.info(s"  ${tc.description}")
    loadProgram(tc.program)
    doSim(timeout, tc.name)
  }

  /** Load program - subclass implementation */
  protected def loadProgram(program: Program): Unit
}

// ==================== Concrete test types ====================

/** Instruction directed test */
trait InstrDirectedTest extends TestRunner {
  val cp: YavgCoreParam
  val supportedInstrs: Seq[Instruction]

  def testCases: List[TestCase] =
    InstrDirectedCases.all(cp).filter(tc =>
      TestInfra.canRun(tc.program, supportedInstrs)
    )

  override def run(timeout: Long): Unit = {
    val cases = testCases
    logger.info(s"Running ${cases.size} directed test cases")
    cases.foreach { tc =>
      runCase(tc, timeout)
    }
  }
}

/** Instruction random test */
trait InstrRandomTest extends TestRunner {
  val cp: YavgCoreParam
  val supportedInstrs: Seq[Instruction]

  def testCases: List[TestCase] = InstrRandomCases.all(cp, supportedInstrs)

  override def run(timeout: Long): Unit = {
    val cases = testCases
    logger.info(s"Running ${cases.size} random test cases")
    cases.foreach { tc =>
      runCase(tc, timeout)
    }
  }
}

/** Function directed test */
trait FuncDirectedTest extends TestRunner {
  def run(tc: TestCase, timeout: Long = KernelTestbench.DefaultTimeout): Unit = runCase(tc, timeout)

  override def run(timeout: Long): Unit =
    throw new UnsupportedOperationException("Use run(tc: TestCase, timeout: Long) instead")
}
