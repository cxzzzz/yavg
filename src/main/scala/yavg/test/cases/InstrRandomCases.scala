package yavg.test.cases

import org.scalacheck.Gen
import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import yavg.test.cases.InstrRandomizer
import TestInfra._

/** 指令随机测试用例 */
object InstrRandomCases {

  def all(cp: YavgCoreParam, supported: Seq[Instruction]): List[TestCase] =
    supported.map(forInstr(_, cp)).toList

  private def forInstr(instr: Instruction, cp: YavgCoreParam): TestCase = instr match {
    case i: RType      => arith(i, cp)
    case i: ShiftIType => shiftI(i, cp)
    case i: BType      => branch(i, cp)
    case _: JAL        => jal(cp)
    case _: JALR       => jalr(cp)
    case i: Load       => load(i, cp)
    case i: Store      => store(i, cp)
    case _: SPLIT      => split(cp)
    case _: JOIN       => join(cp)
    case _: PRED       => pred(cp)
    case _: TMC        => tmc(cp)
    case _: WSPAWN     => wspawn(cp)
    case _: BAR        => bar(cp)
    case _: CSRRS      => csrrs(cp)
    case _: CSRRC      => csrrc(cp)
    case _: LUI        => lui(cp)
    case _: AUIPC      => auipc(cp)
    case _: FENCE      => fence(cp)
    case i: IType      => arith(i, cp)  // Must be after CSRRS/CSRRC (IType subclasses)
    case _             => generic(instr, cp)
  }

  // ==================== 算术指令 ====================

  private def arith(instr: Instruction, cp: YavgCoreParam): TestCase =
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random test for ${instr.getClass.getSimpleName}",
      program = Program.empty.codeAt(0L)(
        (randomWarpSetup(cp) ++ randomRegInit(cp) :+
          InstrRandomizer.sample(instr) :+ exit): _*
      ),
      tags = Set("random")
    )

  private def shiftI(instr: ShiftIType, cp: YavgCoreParam): TestCase = {
    val shamt = Gen.choose(0, 31).sample.get
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random shift test with shamt=$shamt",
      program = Program.empty.codeAt(0L)(
        (randomWarpSetup(cp) ++ randomRegInit(cp) :+
          InstrRandomizer.sample(instr).IMM(shamt) :+ exit): _*
      ),
      tags = Set("random")
    )
  }

  // ==================== 分支指令 ====================

  private def branch(instr: BType, cp: YavgCoreParam): TestCase = {
    val condVal = Gen.choose(0, 1).sample.get
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random branch test",
      program = Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(condVal),
        ADDI().RS1(0).RD(2).IMM(0),
        InstrRandomizer.sample(instr).RS1(1).RS2(2).IMM(4),
        ORI().RS1(0).RD(3).IMM(1),        // not-taken
        JAL().RD(0).IMM(2),
        ORI().RS1(0).RD(3).IMM(2),        // taken
        exit
      ),
      tags = Set("random")
    )
  }

  // ==================== 跳转指令 ====================

  private def jal(cp: YavgCoreParam): TestCase = {
    // 用 loadImmediate 作为填充，每条 2 指令 = 8 字节
    // 3 条 loadImmediate = 24 字节，填充区域 0x04-0x1B
    // targetAddr 需要 >= 0x1C = 28
    // offset = targetAddr / 2 - 2（因为 JAL offset 以半字为单位，且基址是 PC）
    val offset = Gen.choose(12, 32).retryUntil(_ % 2 == 0).sample.get
    val targetAddr = offset * 2
    TestCase(
      name = "random_JAL",
      description = s"Random JAL with offset=$offset",
      program = Program.empty
        .codeAt(0L)(
          (Seq(JAL().RD(1).IMM(offset))
            ++ loadImmediate(0xDEAD, 5)
            ++ loadImmediate(0xDEAD, 5)
            ++ loadImmediate(0xDEAD, 5)): _*
        )
        .codeAt(targetAddr)(
          ORI().RS1(0).RD(2).IMM(42),
          exit
        ),
      tags = Set("random")
    )
  }

  private def jalr(cp: YavgCoreParam): TestCase = {
    val targetAddr = Gen.choose(0x20, 0x100).retryUntil(_ % 4 == 0).sample.get
    TestCase(
      name = "random_JALR",
      description = s"Random JALR to 0x${targetAddr.toHexString}",
      program = Program.empty
        .codeAt(0L)(
          (loadImmediate(targetAddr, 1) ++ Seq(
            JALR().RD(2).RS1(1).IMM(0)
          ) ++ loadImmediate(0xDEAD, 5) ++ loadImmediate(0xDEAD, 5)): _*
        )
        .codeAt(targetAddr)(
          ORI().RS1(0).RD(3).IMM(99),
          exit
        ),
      tags = Set("random")
    )
  }

  // ==================== Load/Store ====================

  private def load(instr: Load, cp: YavgCoreParam): TestCase = {
    val baseAddr = Gen.choose(0x1000, 0x7000).sample.get & ~3  // aligned, within 32 KiB ROM
    val offset = Gen.choose(0, 0x100).sample.get & ~3
    val data = Gen.choose(0, 0xffffffffL).sample.get

    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random load from 0x${(baseAddr + offset).toHexString}",
      program = Program.empty
        .codeAt(0L)(
          (loadImmediate(baseAddr, 1) ++ Seq(
            InstrRandomizer.sample(instr).RS1(1).IMM(offset),
            exit
          )): _*
        )
        .dataAt(baseAddr + offset, bigIntToBytes(BigInt(data))),
      tags = Set("random")
    )
  }

  private def store(instr: Store, cp: YavgCoreParam): TestCase = {
    val baseAddr = Gen.choose(0x1000, 0x7000).sample.get & ~3
    val offset = Gen.choose(0, 0x100).sample.get & ~3
    val data = Gen.choose(0, 0xffffffffL).sample.get

    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random store to 0x${(baseAddr + offset).toHexString}",
      program = Program.empty
        .codeAt(0L)(
          (loadImmediate(baseAddr, 1)
            ++ loadImmediate(data, 2)
            ++ Seq(
              InstrRandomizer.sample(instr).RS1(1).RS2(2).IMM(offset),
              LW().RS1(1).RD(3).IMM(offset),       // read back
              exit
            )): _*
        )
        .dataAt(baseAddr + offset, Array(0x55, 0xaa.toByte, 0x33, 0xcc.toByte)),
      tags = Set("random")
    )
  }

  // ==================== Warp 控制 ====================

  private def split(cp: YavgCoreParam): TestCase = {
    val fullMask = fullThreadMask(cp)
    TestCase(
      name = "random_SPLIT",
      description = "Random SPLIT test",
      program = Program.empty.codeAt(0L)(
        ORI().RS1(0).RD(1).IMM(fullMask),
        TMC().RS1(1),
        CSRRS().RS1(0).IMM(0xF14).RD(10),
        ANDI().RS1(10).RD(11).IMM(1),         // random condition based on thread ID
        ADDI().RS1(0).RD(4).IMM(8 * 4),
        SPLIT().RS1(11).RS2(4).RD(5),
        ORI().RS1(0).RD(6).IMM(100),
        JOIN().RS1(5),
        exit
      ),
      tags = Set("random")
    )
  }

  private def join(cp: YavgCoreParam): TestCase = {
    val fullMask = fullThreadMask(cp)
    TestCase(
      name = "random_JOIN",
      description = "Random JOIN test",
      program = Program.empty.codeAt(0L)(
        ORI().RS1(0).RD(1).IMM(fullMask),
        TMC().RS1(1),
        CSRRS().RS1(0).IMM(0xF14).RD(10),
        ANDI().RS1(10).RD(11).IMM(1),
        ADDI().RS1(0).RD(4).IMM(8 * 4),
        SPLIT().RS1(11).RS2(4).RD(5),
        ORI().RS1(0).RD(6).IMM(100),
        JOIN().RS1(5),
        exit
      ),
      tags = Set("random")
    )
  }

  private def pred(cp: YavgCoreParam): TestCase = {
    val fullMask = fullThreadMask(cp)
    val neg = Gen.oneOf(0, 1).sample.get
    val exitCond = if (neg == 1) 1 else 0
    TestCase(
      name = "random_PRED",
      description = s"Random PRED test (neg=$neg)",
      program = Program.empty.codeAt(0L)(
        ORI().RS1(0).RD(1).IMM(fullMask),
        TMC().RS1(1),
        CSRRS().RS1(0).IMM(0xCC4).RD(2),
        CSRRS().RS1(0).IMM(0xCC0).RD(10),
        ANDI().RS1(10).RD(11).IMM(1),
        PRED().RS1(11).RS2(2).NEG(neg),
        ORI().RS1(0).RD(6).IMM(100),
        ADDI().RS1(0).RD(11).IMM(exitCond),
        PRED().RS1(11).RS2(2).NEG(neg),
        ORI().RS1(0).RD(7).IMM(200),
        exit
      ),
      tags = Set("random")
    )
  }

  private def tmc(cp: YavgCoreParam): TestCase = {
    val mask = randomThreadMask(cp)
    TestCase(
      name = "random_TMC",
      description = s"Random TMC with mask=0x${mask.toHexString}",
      program = Program.empty.codeAt(0L)(
        ORI().RS1(0).RD(1).IMM(mask),
        TMC().RS1(1),
        exit
      ),
      tags = Set("random")
    )
  }

  private def wspawn(cp: YavgCoreParam): TestCase = {
    val warpNum = Gen.choose(1, cp.warpNum).sample.get
    val targetPC = Gen.choose(0x20, 0x100).retryUntil(_ % 4 == 0).sample.get

    TestCase(
      name = "random_WSPAWN",
      description = s"Random WSPAWN with $warpNum warps",
      program = Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(warpNum),
          ADDI().RS1(0).RD(2).IMM(targetPC),
          WSPAWN().RS1(1).RS2(2),
          exit
        )
        .codeAt(targetPC)(
          exit
        ),
      tags = Set("random")
    )
  }

  private def bar(cp: YavgCoreParam): TestCase = {
    val barrierSize = Gen.choose(2, cp.warpNum).sample.get
    val barrierId = Gen.choose(0, cp.warpNum / 2 - 1).sample.get

    TestCase(
      name = "random_BAR",
      description = s"Random BAR with size=$barrierSize, id=$barrierId",
      program = Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(barrierSize),
        ADDI().RS1(0).RD(2).IMM(12),
        WSPAWN().RS1(1).RS2(2),
        ADDI().RS1(0).RD(5).IMM(barrierId),
        ADDI().RS1(0).RD(6).IMM(barrierSize),
        BAR().RS1(5).RS2(6),
        ORI().RS1(0).RD(3).IMM(42),
        exit
      ),
      tags = Set("random")
    )
  }

  // ==================== CSR 指令 ====================

  private def csrrs(cp: YavgCoreParam): TestCase = {
    val csrAddr = Gen.oneOf(Seq(0xCC0, 0xCC1, 0xCC4, 0xF14)).sample.get
    TestCase(
      name = "random_CSRRS",
      description = s"Random CSRRS with csr=0x${csrAddr.toHexString}",
      program = Program.empty.codeAt(0L)(
        CSRRS().RS1(0).IMM(csrAddr).RD(1),
        exit
      ),
      tags = Set("random")
    )
  }

  private def csrrc(cp: YavgCoreParam): TestCase = {
    val csrAddr = Gen.oneOf(Seq(0xCC0, 0xCC1, 0xCC4, 0xF14)).sample.get
    TestCase(
      name = "random_CSRRC",
      description = s"Random CSRRC with csr=0x${csrAddr.toHexString}",
      program = Program.empty.codeAt(0L)(
        CSRRC().RS1(0).IMM(csrAddr).RD(1),
        exit
      ),
      tags = Set("random")
    )
  }

  // ==================== 其他指令 ====================

  private def lui(cp: YavgCoreParam): TestCase = {
    val imm = Gen.choose(0, 0xfffff).sample.get
    TestCase(
      name = "random_LUI",
      description = s"Random LUI with imm=0x${imm.toHexString}",
      program = Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(imm),
        exit
      ),
      tags = Set("random")
    )
  }

  private def auipc(cp: YavgCoreParam): TestCase = {
    val imm = Gen.choose(0, 0xfffff).sample.get
    TestCase(
      name = "random_AUIPC",
      description = s"Random AUIPC with imm=0x${imm.toHexString}",
      program = Program.empty.codeAt(0L)(
        AUIPC().RD(1).IMM(imm),
        exit
      ),
      tags = Set("random")
    )
  }

  private def fence(cp: YavgCoreParam): TestCase =
    TestCase(
      name = "random_FENCE",
      description = "Random FENCE test",
      program = Program.empty.codeAt(0L)(
        FENCE(),
        exit
      ),
      tags = Set("random")
    )

  private def generic(instr: Instruction, cp: YavgCoreParam): TestCase =
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random test for ${instr.getClass.getSimpleName}",
      program = Program.empty.codeAt(0L)(
        (randomWarpSetup(cp) ++ randomRegInit(cp) :+
          InstrRandomizer.sample(instr) :+ exit): _*
      ),
      tags = Set("random")
    )
}
