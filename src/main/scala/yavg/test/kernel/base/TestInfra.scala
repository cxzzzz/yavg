package yavg.test.kernel.base

import org.scalacheck.Gen
import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import yavg.test.lib.InstrRandomizer

/** Test program */
case class Program(
  segments: Map[Long, Seq[Instruction]] = Map.empty,
  initData: Map[Long, Array[Byte]] = Map.empty,
  startupPC: Long = 0L
) {
  /** Add instruction segment */
  def instrAt(addr: Long)(instrs: Instruction*): Program =
    copy(segments = segments + (addr -> instrs.toSeq))

  /** Add data segment */
  def dataAt(addr: Long, bytes: Array[Byte]): Program =
    copy(initData = initData + (addr -> bytes))

  /** Set startup PC */
  def startAt(pc: Long): Program = copy(startupPC = pc)
}

object Program {
  def empty: Program = Program()

  /** Load program from binary file */
  def fromBinary(path: String, loadAddr: Long = 0L): Program = {
    val bin = new java.io.FileInputStream(path)
    val binData = new Array[Byte](bin.available())
    bin.read(binData)
    bin.close()
    Program.empty.dataAt(loadAddr, binData).startAt(loadAddr)
  }
}

/** Test case */
case class TestCase(
  name: String,
  description: String,
  program: Program,
  tags: Set[String] = Set.empty
)

/** Test infrastructure */
object TestInfra {

  // ==================== Common utilities ====================

  def exit: Instruction = TMC().RS1(0)

  def fullThreadMask(cp: YavgCoreParam): Int =
    (1 << cp.threadNumPerWarp) - 1

  def randomThreadMask(cp: YavgCoreParam): Int =
    Gen.choose(1, fullThreadMask(cp)).sample.get

  // ==================== Instruction sequence generation ====================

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

  // ==================== Test support ====================

  /** Load 32-bit immediate to register, returns instruction sequence */
  def loadImmediate(value: Long, rd: Int): Seq[Instruction] = {
    val imm = BigInt(value & 0xFFFFFFFFL)

    // Check if single ADDI suffices (-2048 ~ 2047)
    if (imm >= -2048 && imm <= 2047) {
      return Seq(ADDI().RS1(0).RD(rd).IMM(imm.toInt))
    }

    // Need LUI + ADDI
    val low12 = (imm & 0xFFF).toInt
    val high20 = ((imm >> 12) & 0xFFFFF).toInt

    // ADDI immediate is 12-bit signed
    // If low12 >= 2048, ADDI treats it as negative, need to adjust high20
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

  /** Convert BigInt to little-endian byte array */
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
