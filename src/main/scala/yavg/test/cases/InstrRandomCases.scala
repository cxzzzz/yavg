package yavg.test.cases

import scribe.AnyLogging
import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import Asm._

import scala.util.Random

/** 指令随机测试用例（支持通过 YAVG_SEED / -Dyavg.seed 复现） */
object InstrRandomCases extends AnyLogging {

  def resolveSeed(): Long =
    sys.props.get("yavg.seed")
      .orElse(sys.env.get("YAVG_SEED"))
      .map(_.trim)
      .filter(_.nonEmpty)
      .map(_.toLong)
      .getOrElse(Random.nextLong())

  def all(
    cp: YavgCoreParam,
    supported: Seq[Instruction],
    seed: Long = resolveSeed()
  ): List[TestCase] = {
    logger.info(s"Generating random instruction tests with seed=$seed (reproduce via YAVG_SEED=$seed)")
    val rng = new Random(seed)
    supported.map(forInstr(_, cp, rng)).toList
  }

  private def choose(rng: Random, min: Int, maxInclusive: Int): Int =
    min + rng.nextInt(maxInclusive - min + 1)

  private def randomThreadMask(cp: YavgCoreParam, rng: Random): Int =
    choose(rng, 1, fullThreadMask(cp))

  private def randomWarpSetup(cp: YavgCoreParam, rng: Random): AsmItem = {
    val activeWarpNum = choose(rng, 1, cp.warpNum)
    val entry = Label("warp_entry")
    Seq[AsmItem](
      ADDI().RS1(0).RD(1).IMM(activeWarpNum),
      LA(2, entry),
      WSPAWN().RS1(1).RS2(2),
      entry
    )
  }

  private def randomRegInit(cp: YavgCoreParam, rng: Random): Seq[Instruction] =
    (for (i <- 1 until cp.gpRegisterNum) yield {
      Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI(), rng).RS1(i).RD(i))
    }).flatten

  private def forInstr(instr: Instruction, cp: YavgCoreParam, rng: Random): TestCase = instr match {
    case i: RType      => arith(i, cp, rng)
    case i: ShiftIType => shiftI(i, cp, rng)
    case i: BType      => branch(i, cp, rng)
    case _: JAL        => jal(cp, rng)
    case _: JALR       => jalr(cp, rng)
    case i: Load       => load(i, cp, rng)
    case i: Store      => store(i, cp, rng)
    case _: SPLIT      => split(cp, rng)
    case _: JOIN       => join(cp, rng)
    case _: PRED       => pred(cp, rng)
    case _: TMC        => tmc(cp, rng)
    case _: WSPAWN     => wspawn(cp, rng)
    case _: BAR        => bar(cp, rng)
    case _: CSRRS      => csrrs(rng)
    case _: CSRRC      => csrrc(rng)
    case _: LUI        => lui(rng)
    case _: AUIPC      => auipc(rng)
    case _: FENCE      => fence()
    case i: IType      => arith(i, cp, rng) // Must be after CSRRS/CSRRC (IType subclasses)
    case _             => generic(instr, cp, rng)
  }

  // ==================== 算术指令 ====================

  private def arith(instr: Instruction, cp: YavgCoreParam, rng: Random): TestCase =
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random test for ${instr.getClass.getSimpleName}",
      program = Program.asm(
        randomWarpSetup(cp, rng),
        randomRegInit(cp, rng),
        InstrRandomizer.sample[Instruction](instr, rng),
        EXIT()
      )
    )

  private def shiftI(instr: ShiftIType, cp: YavgCoreParam, rng: Random): TestCase = {
    val shamt = choose(rng, 0, 31)
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random shift test with shamt=$shamt",
      program = Program.asm(
        randomWarpSetup(cp, rng),
        randomRegInit(cp, rng),
        InstrRandomizer.sample(instr, rng).IMM(shamt),
        EXIT()
      )
    )
  }

  // ==================== 分支指令 ====================

  private def branch(instr: BType, cp: YavgCoreParam, rng: Random): TestCase = {
    val condVal = choose(rng, 0, 1)
    val taken = Label("taken")
    val done = Label("done")
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = "Random branch test",
      program = Program.asm(
        ADDI().RS1(0).RD(1).IMM(condVal),
        ADDI().RS1(0).RD(2).IMM(0),
        InstrRandomizer.sample(instr, rng).RS1(1).RS2(2).TO(taken),
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).TO(done),
        taken,
        ORI().RS1(0).RD(3).IMM(2),
        done,
        EXIT()
      )
    )
  }

  // ==================== 跳转指令 ====================

  private def jal(cp: YavgCoreParam, rng: Random): TestCase = {
    val target = Label("target")
    val padCount = choose(rng, 2, 8)
    TestCase(
      name = "random_JAL",
      description = s"Random JAL skipping $padCount filler pairs",
      program = Program.asm(
        JAL().RD(1).TO(target),
        Seq.fill(padCount)(LI(5, 0xDEAD)),
        target,
        ORI().RS1(0).RD(2).IMM(42),
        EXIT()
      )
    )
  }

  private def jalr(cp: YavgCoreParam, rng: Random): TestCase = {
    val targetAddr = (choose(rng, 0x20, 0x100) & ~3).toLong
    val target = Label("target")
    TestCase(
      name = "random_JALR",
      description = s"Random JALR to 0x${targetAddr.toHexString}",
      program = Program.asm(
        LA(1, target),
        JALR().RD(2).RS1(1).IMM(0),
        LI(5, 0xDEAD),
        AT(targetAddr),
        target,
        ORI().RS1(0).RD(3).IMM(99),
        EXIT()
      )
    )
  }

  // ==================== Load/Store ====================

  private def load(instr: Load, cp: YavgCoreParam, rng: Random): TestCase = {
    val baseAddr = (choose(rng, 0x1000, 0x7000) & ~3).toLong // aligned, within 32 KiB ROM
    val offset = choose(rng, 0, 0x100) & ~3
    val data = rng.nextInt().toLong & 0xffffffffL

    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random load from 0x${(baseAddr + offset).toHexString}",
      program = Program.asm(
        LI(1, baseAddr),
        InstrRandomizer.sample(instr, rng).RS1(1).IMM(offset),
        EXIT()
      ).dataAt(baseAddr + offset, bigIntToBytes(BigInt(data)))
    )
  }

  private def store(instr: Store, cp: YavgCoreParam, rng: Random): TestCase = {
    val baseAddr = (choose(rng, 0x1000, 0x7000) & ~3).toLong
    val offset = choose(rng, 0, 0x100) & ~3
    val data = rng.nextInt().toLong & 0xffffffffL

    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random store to 0x${(baseAddr + offset).toHexString}",
      program = Program.asm(
        LI(1, baseAddr),
        LI(2, data),
        InstrRandomizer.sample(instr, rng).RS1(1).RS2(2).IMM(offset),
        LW().RS1(1).RD(3).IMM(offset),
        EXIT()
      ).dataAt(baseAddr + offset, Array(0x55, 0xaa.toByte, 0x33, 0xcc.toByte))
    )
  }

  // ==================== Warp 控制 ====================

  private def splitJoinCase(name: String, desc: String, cp: YavgCoreParam, rng: Random): TestCase = {
    val activeMask = randomThreadMask(cp, rng)
    val fullMask = if (cp.threadNumPerWarp >= 32) -1 else (1 << cp.threadNumPerWarp) - 1
    val condMask = rng.nextInt() & fullMask
    val elseLabel = Label("else")
    val joinLabel = Label("join")
    TestCase(
      name = name,
      description = s"$desc (tmask=0x${activeMask.toHexString}, condMask=0x${condMask.toHexString})",
      program = Program.asm(
        LI(1, activeMask.toLong & 0xFFFFFFFFL),
        TMC().RS1(1),
        CSRRS().RS1(0).IMM(CSR.TID).RD(10),
        LI(12, condMask.toLong & 0xFFFFFFFFL),
        SRL().RS1(12).RS2(10).RD(11),
        ANDI().RS1(11).RD(11).IMM(1),
        LA(4, elseLabel),
        SPLIT().RS1(11).RS2(4).RD(5),
        BEQ().RS1(11).RS2(0).TO(elseLabel),
        ORI().RS1(0).RD(6).IMM(100),
        JAL().RD(0).TO(joinLabel),
        elseLabel,
        ORI().RS1(0).RD(6).IMM(200),
        joinLabel,
        JOIN().RS1(5),
        CSRRS().RS1(0).IMM(CSR.TMASK).RD(7),
        EXIT()
      )
    )
  }

  private def split(cp: YavgCoreParam, rng: Random): TestCase =
    splitJoinCase("random_SPLIT", "Random SPLIT test", cp, rng)

  private def join(cp: YavgCoreParam, rng: Random): TestCase =
    splitJoinCase("random_JOIN", "Random JOIN test", cp, rng)

  private def pred(cp: YavgCoreParam, rng: Random): TestCase = {
    val fullMask = fullThreadMask(cp)
    val neg = choose(rng, 0, 1)
    val exitCond = if (neg == 1) 1 else 0
    TestCase(
      name = "random_PRED",
      description = s"Random PRED test (neg=$neg)",
      program = Program.asm(
        ORI().RS1(0).RD(1).IMM(fullMask),
        TMC().RS1(1),
        CSRRS().RS1(0).IMM(CSR.TMASK).RD(2),
        CSRRS().RS1(0).IMM(CSR.TID).RD(10),
        ANDI().RS1(10).RD(11).IMM(1),
        PRED().RS1(11).RS2(2).NEG(neg),
        ORI().RS1(0).RD(6).IMM(100),
        ADDI().RS1(0).RD(11).IMM(exitCond),
        PRED().RS1(11).RS2(2).NEG(neg),
        ORI().RS1(0).RD(7).IMM(200),
        EXIT()
      )
    )
  }

  private def tmc(cp: YavgCoreParam, rng: Random): TestCase = {
    val mask = randomThreadMask(cp, rng)
    TestCase(
      name = "random_TMC",
      description = s"Random TMC with mask=0x${mask.toHexString}",
      program = Program.asm(
        ORI().RS1(0).RD(1).IMM(mask),
        TMC().RS1(1),
        EXIT()
      )
    )
  }

  private def wspawn(cp: YavgCoreParam, rng: Random): TestCase = {
    val warpNum = choose(rng, 1, cp.warpNum)
    val targetPC = (choose(rng, 0x20, 0x100) & ~3).toLong
    val worker = Label("worker")

    TestCase(
      name = "random_WSPAWN",
      description = s"Random WSPAWN with $warpNum warps",
      program = Program.asm(
        ADDI().RS1(0).RD(1).IMM(warpNum),
        LA(2, worker),
        WSPAWN().RS1(1).RS2(2),
        EXIT(),
        AT(targetPC),
        worker,
        EXIT()
      )
    )
  }

  private def bar(cp: YavgCoreParam, rng: Random): TestCase = {
    val barrierSize = choose(rng, 2, cp.warpNum)
    val barrierId = choose(rng, 0, cp.warpNum / 2 - 1)
    val entry = Label("bar_entry")

    TestCase(
      name = "random_BAR",
      description = s"Random BAR with size=$barrierSize, id=$barrierId",
      program = Program.asm(
        ADDI().RS1(0).RD(1).IMM(barrierSize),
        LA(2, entry),
        WSPAWN().RS1(1).RS2(2),
        entry,
        ADDI().RS1(0).RD(5).IMM(barrierId),
        ADDI().RS1(0).RD(6).IMM(barrierSize),
        BAR().RS1(5).RS2(6),
        ORI().RS1(0).RD(3).IMM(42),
        EXIT()
      )
    )
  }

  // ==================== CSR 指令 ====================

  private def csrrs(rng: Random): TestCase = {
    val csrAddr = CSR.ALL(rng.nextInt(CSR.ALL.length))
    TestCase(
      name = "random_CSRRS",
      description = s"Random CSRRS with csr=0x${csrAddr.toHexString}",
      program = Program.asm(
        CSRRS().RS1(0).IMM(csrAddr).RD(1),
        EXIT()
      )
    )
  }

  private def csrrc(rng: Random): TestCase = {
    val csrAddr = CSR.ALL(rng.nextInt(CSR.ALL.length))
    TestCase(
      name = "random_CSRRC",
      description = s"Random CSRRC with csr=0x${csrAddr.toHexString}",
      program = Program.asm(
        CSRRC().RS1(0).IMM(csrAddr).RD(1),
        EXIT()
      )
    )
  }

  // ==================== 其他指令 ====================

  private def lui(rng: Random): TestCase = {
    val imm = choose(rng, 0, 0xfffff)
    TestCase(
      name = "random_LUI",
      description = s"Random LUI with imm=0x${imm.toHexString}",
      program = Program.asm(
        LUI().RD(1).IMM(imm),
        EXIT()
      )
    )
  }

  private def auipc(rng: Random): TestCase = {
    val imm = choose(rng, 0, 0xfffff)
    TestCase(
      name = "random_AUIPC",
      description = s"Random AUIPC with imm=0x${imm.toHexString}",
      program = Program.asm(
        AUIPC().RD(1).IMM(imm),
        EXIT()
      )
    )
  }

  private def fence(): TestCase =
    TestCase(
      name = "random_FENCE",
      description = "Random FENCE test",
      program = Program.asm(
        FENCE(),
        EXIT()
      )
    )

  private def generic(instr: Instruction, cp: YavgCoreParam, rng: Random): TestCase =
    TestCase(
      name = s"random_${instr.getClass.getSimpleName}",
      description = s"Random test for ${instr.getClass.getSimpleName}",
      program = Program.asm(
        randomWarpSetup(cp, rng),
        randomRegInit(cp, rng),
        InstrRandomizer.sample[Instruction](instr, rng),
        EXIT()
      )
    )
}
