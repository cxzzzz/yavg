package yavg.test.runner

import scribe.AnyLogging
import yavg.test.cases._

/** Test runner - responsible for running TestCase */
trait TestRunner extends AnyLogging {

  /** Run single TestCase */
  def run(tc: TestCase): Unit = {
    logger.info(s"Running: ${tc.name}")
    logger.info(s"  ${tc.description}")
    doSim(tc.name, tc.program)
  }

  /** Run multiple TestCases */
  def run(cases: List[TestCase]): Unit = cases.foreach(run)

  /** Run simulation - subclasses implement hardware simulation logic */
  protected def doSim(name: String, program: Program): Unit
}
