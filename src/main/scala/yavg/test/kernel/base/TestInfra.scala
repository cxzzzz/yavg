package yavg.test.kernel.base

import org.scalacheck.Gen
import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import yavg.test.lib.InstrRandomizer

/** 测试程序 */
case class Program(
  segments: Map[Long, Seq[Instruction]] = Map.empty,
  initData: Map[Long, Array[Byte]] = Map.empty,
  startupPC: Long = 0L
) {
  /** 添加指令段 */
  def instrAt(addr: Long)(instrs: Instruction*): Program =
    copy(segments = segments + (addr -> instrs.toSeq))

  /** 添加数据段 */
  def dataAt(addr: Long, bytes: Array[Byte]): Program =
    copy(initData = initData + (addr -> bytes))

  /** 设置启动 PC */
  def startAt(pc: Long): Program = copy(startupPC = pc)
}

object Program {
  def empty: Program = Program()
}

/** 测试用例 */
case class TestCase(
  name: String,
  description: String,
  program: Program,
  tags: Set[String] = Set.empty
)

/** 二进制 kernel 测试配置 */
case class BinTestCase(
  name: String,
  description: String,
  binPath: String,
  loadAddr: Long = 0L,
  timeout: Long
)

/** 测试基础设施 */
object TestInfra {

  // ==================== 通用辅助 ====================

  def exit: Instruction = TMC().RS1(0)

  def fullThreadMask(cp: YavgCoreParam): Int =
    (1 << cp.threadNumPerWarp) - 1

  def randomThreadMask(cp: YavgCoreParam): Int =
    Gen.choose(1, fullThreadMask(cp)).sample.get

  // ==================== 指令序列生成 ====================

  def randomWarpSetup(cp: YavgCoreParam): Seq[Instruction] = {
    val activeWarpNum = Gen.choose(1, cp.warpNum).sample.get
    Seq(
      ADDI().RS1(0).RD(1).IMM(activeWarpNum),
      ADDI().RS1(0).RD(2).IMM(12),
      WSPAWN().RS1(1).RS2(2)
    )
  }

  def randomRegInit(cp: YavgCoreParam): Seq[Instruction] = {
    (for (i <- 1 until cp.gpRegisterNum) yield {
      Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI()).RS1(i).RD(i))
    }).flatten
  }

  def getThreadIdSeq(dstReg: Int): Seq[Instruction] =
    Seq(CSRRS().RS1(0).IMM(0xF14).RD(dstReg))

  // ==================== 测试支持 ====================

  /** 加载 32 位立即数到指定寄存器，返回指令序列 */
  def loadImmediate(value: Long, rd: Int): Seq[Instruction] = {
    val imm = BigInt(value & 0xFFFFFFFFL)

    // 检查是否可以用单条 ADDI（-2048 ~ 2047）
    if (imm >= -2048 && imm <= 2047) {
      return Seq(ADDI().RS1(0).RD(rd).IMM(imm.toInt))
    }

    // 需要 LUI + ADDI
    val low12 = (imm & 0xFFF).toInt
    val high20 = ((imm >> 12) & 0xFFFFF).toInt

    // ADDI 的立即数是 12 位有符号数
    // 如果 low12 >= 2048，ADDI 会把它当作负数，需要调整 high20
    val (luiImm, addiImm) = if ((low12 & 0x800) != 0) {
      (high20 + 1, low12 - 4096)
    } else {
      (high20, low12)
    }

    Seq(
      LUI().RD(rd).IMM(luiImm & 0xFFFFF),
      ADDI().RS1(rd).RD(rd).IMM(addiImm)
    )
  }

  def allInstrs(program: Program): Seq[Instruction] =
    program.segments.values.flatten.toSeq

  def canRun(program: Program, supported: Seq[Instruction]): Boolean =
    allInstrs(program).forall(instr =>
      supported.exists(_.getClass == instr.getClass)
    )

  /** 将 BigInt 转换为小端字节数组 */
  def bigIntToBytes(value: BigInt, width: Int = 32): Array[Byte] = {
    val bytes = new Array[Byte](width / 8)
    var v = value
    for (i <- 0 until bytes.length) {
      bytes(i) = (v & 0xff).toByte
      v = v >> 8
    }
    bytes
  }
}
