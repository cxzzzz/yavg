package yavg.test.kernel.base

import scribe.AnyLogging
import yavg.YavgCoreParam
import yavg.isa.Instruction

/** 测试基类 */
trait KernelTestbench extends AnyLogging {

  /** 运行仿真 - 子类实现具体硬件仿真逻辑 */
  def doSim(timeout: Long, name: String): Unit

  /** 入口 */
  def run(timeout: Long): Unit
}

/** 测试运行器 - 负责运行 TestCase */
trait TestRunner extends KernelTestbench {

  /** 运行 TestCase */
  def runCase(tc: TestCase, timeout: Long): Unit = {
    logger.info(s"Running: ${tc.name}")
    logger.info(s"  ${tc.description}")
    loadProgram(tc.program)
    doSim(timeout, tc.name)
  }

  /** 运行 BinTestCase */
  def runCase(tc: BinTestCase): Unit = {
    logger.info(s"Running: ${tc.name}")
    logger.info(s"  ${tc.description}")
    val bin = new java.io.FileInputStream(tc.binPath)
    val binData = new Array[Byte](bin.available())
    bin.read(binData)
    bin.close()
    loadData(tc.loadAddr, binData)
    doSim(tc.timeout, tc.name)
  }

  /** 加载程序 - 子类实现 */
  protected def loadProgram(program: Program): Unit

  /** 加载数据 - 子类实现 */
  protected def loadData(addr: Long, data: Array[Byte]): Unit
}

// ==================== 具体测试类型 ====================

/** 指令定向测试 */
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

/** 指令随机测试 */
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

/** 功能定向测试 */
trait FuncDirectedTest extends TestRunner {
  def run(tc: TestCase, timeout: Long): Unit = runCase(tc, timeout)

  override def run(timeout: Long): Unit =
    throw new UnsupportedOperationException("Use run(tc: TestCase, timeout: Long) instead")
}

/** 二进制 kernel 测试 */
trait BinKernelTest extends TestRunner {
  def run(tc: BinTestCase): Unit = runCase(tc)

  override def run(timeout: Long): Unit =
    throw new UnsupportedOperationException("Use run(tc: BinTestCase) instead")
}
