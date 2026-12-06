package yavg.test.cases

import yavg.YavgCoreParam
import yavg.isa.Yavg._
import Asm._

/** 指令定向测试用例 */
object InstrDirectedCases {

  def all(cp: YavgCoreParam): List[TestCase] =
    arith(cp) ++ branch(cp) ++ jump(cp) ++ loadStore(cp) ++ warpCtrl(cp) ++ other(cp)

  // ==================== 算术指令 ====================

  private def arith(cp: YavgCoreParam): List[TestCase] = List(
    // R-Type 基本功能
    TestCase("ADD_basic", "x3 = 5 + 3",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(0).RD(2).IMM(3),
        ADD().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("ADD_overflow", "32-bit wrap around",
      Program.asm(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xfff),
        ADDI().RS1(0).RD(2).IMM(1),
        ADD().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SUB_basic", "x3 = 10 - 3",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(10),
        ADDI().RS1(0).RD(2).IMM(3),
        SUB().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SLL_basic", "x3 = 1 << 4",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(1),
        ADDI().RS1(0).RD(2).IMM(4),
        SLL().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SRL_basic", "x3 = 16 >> 2",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(16),
        ADDI().RS1(0).RD(2).IMM(2),
        SRL().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SRA_basic", "Arithmetic right shift of negative",
      Program.asm(
        LI(1, -16),
        ADDI().RS1(0).RD(2).IMM(2),
        SRA().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SLT_basic", "Signed less than",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(-1),
        ADDI().RS1(0).RD(2).IMM(1),
        SLT().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("SLTU_basic", "Unsigned less than",
      Program.asm(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xff0),
        ADDI().RS1(0).RD(2).IMM(1),
        SLTU().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("XOR_basic", "x3 = 0xFF ^ 0x0F",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0xFF),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        XOR().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("OR_basic", "x3 = 0xF0 | 0x0F",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0xF0),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        OR().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("AND_basic", "x3 = 0xFF & 0x0F",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0xFF),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        AND().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    // M-Type
    TestCase("MUL_basic", "x3 = 6 * 7",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(6),
        ADDI().RS1(0).RD(2).IMM(7),
        MUL().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("MULH_basic", "High 32 bits of signed multiply",
      Program.asm(
        LUI().RD(1).IMM(0x80000),
        LUI().RD(2).IMM(0x80000),
        MULH().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    // DIV-Type 边界测试
    TestCase("DIV_basic", "x3 = 123 / 7",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(7),
        DIV().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("DIV_by_zero", "Division by zero returns -1",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        DIV().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("DIV_overflow", "MIN_INT / -1 returns MIN_INT",
      Program.asm(
        LUI().RD(1).IMM(0x80000),
        ADDI().RS1(0).RD(2).IMM(-1),
        DIV().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("DIVU_by_zero", "Unsigned division by zero",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        DIVU().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("REM_basic", "x3 = 123 % 7",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(7),
        REM().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("REM_by_zero", "Remainder by zero returns dividend",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        REM().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    TestCase("REMU_by_zero", "Unsigned remainder by zero",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        REMU().RS1(1).RS2(2).RD(3),
        EXIT()
      )),

    // I-Type
    TestCase("ADDI_basic", "x2 = x1 + 100",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(1).RD(2).IMM(100),
        EXIT()
      )),

    TestCase("ADDI_negative", "ADDI with negative immediate",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(100),
        ADDI().RS1(1).RD(2).IMM(-50),
        EXIT()
      )),

    TestCase("SLTI_basic", "Signed less than immediate",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(-1),
        SLTI().RS1(1).RD(2).IMM(0),
        EXIT()
      )),

    // ShiftI
    TestCase("SLLI_basic", "x2 = 1 << 10",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(1),
        SLLI().RS1(1).RD(2).IMM(10),
        EXIT()
      )),

    TestCase("SLLI_zero", "Shift by 0",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x55),
        SLLI().RS1(1).RD(2).IMM(0),
        EXIT()
      )),

    TestCase("SRLI_basic", "x2 = 1024 >> 5",
      Program.asm(
        LI(1, 1024),
        SRLI().RS1(1).RD(2).IMM(5),
        EXIT()
      )),

    TestCase("SRAI_basic", "Arithmetic right shift immediate",
      Program.asm(
        LI(1, -16),
        SRAI().RS1(1).RD(2).IMM(2),
        EXIT()
      ))
  )

  // ==================== 分支指令 ====================

  private def branchCase(
    name: String,
    desc: String,
    setup: Seq[AsmItem],
    cond: BType
  ): TestCase = {
    val taken = Label("taken")
    val done = Label("done")
    TestCase(name, desc,
      Program.asm(
        setup,
        cond.TO(taken),
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).TO(done),
        taken,
        ORI().RS1(0).RD(3).IMM(2),
        done,
        EXIT()
      ))
  }

  private def branch(cp: YavgCoreParam): List[TestCase] = List(
    branchCase("BEQ_taken", "Branch taken when equal",
      Seq(ADDI().RS1(0).RD(1).IMM(5), ADDI().RS1(0).RD(2).IMM(5)),
      BEQ().RS1(1).RS2(2)),

    branchCase("BEQ_notTaken", "Branch not taken when not equal",
      Seq(ADDI().RS1(0).RD(1).IMM(5), ADDI().RS1(0).RD(2).IMM(6)),
      BEQ().RS1(1).RS2(2)),

    branchCase("BNE_taken", "Branch taken when not equal",
      Seq(ADDI().RS1(0).RD(1).IMM(5), ADDI().RS1(0).RD(2).IMM(6)),
      BNE().RS1(1).RS2(2)),

    branchCase("BLT_taken", "Branch if less than (signed)",
      Seq(ADDI().RS1(0).RD(1).IMM(-1), ADDI().RS1(0).RD(2).IMM(1)),
      BLT().RS1(1).RS2(2)),

    branchCase("BGE_taken", "Branch if greater or equal (signed)",
      Seq(ADDI().RS1(0).RD(1).IMM(0), ADDI().RS1(0).RD(2).IMM(-1)),
      BGE().RS1(1).RS2(2)),

    branchCase("BLTU_taken", "Branch if less than (unsigned)",
      Seq(ADDI().RS1(0).RD(1).IMM(1), LI(2, 0xffffffffL)),
      BLTU().RS1(1).RS2(2)),

    branchCase("BGEU_taken", "Branch if greater or equal (unsigned)",
      Seq(LI(1, 0xffffffffL), ADDI().RS1(0).RD(2).IMM(1)),
      BGEU().RS1(1).RS2(2))
  )

  // ==================== 跳转指令 ====================

  private def jump(cp: YavgCoreParam): List[TestCase] = {
    val jalFwdTarget = Label("target")
    val jalBwdTarget = Label("target")
    val jalrTarget = Label("target")
    val jalrOffTarget = Label("target")

    List(
      TestCase("JAL_forward", "JAL forward jump, RD = PC + 4",
        Program.asm(
          JAL().RD(1).TO(jalFwdTarget),
          LI(5, 0xDEAD),
          LI(5, 0xDEAD),
          LI(5, 0xDEAD),
          LI(5, 0xDEAD),
          jalFwdTarget,
          ORI().RS1(0).RD(2).IMM(42),
          EXIT()
        )),

      TestCase("JAL_backward", "JAL backward jump",
        Program.asm(
          jalBwdTarget,
          ORI().RS1(0).RD(3).IMM(99),
          EXIT(),
          AT(0x20L),
          JAL().RD(1).TO(jalBwdTarget),
          LI(5, 0xDEAD)
        ).startAt(0x20L)),

      TestCase("JALR_basic", "JALR register indirect jump",
        Program.asm(
          LA(1, jalrTarget),
          JALR().RD(2).RS1(1).IMM(0),
          LI(5, 0xDEAD),
          LI(5, 0xDEAD),
          jalrTarget,
          ORI().RS1(0).RD(3).IMM(99),
          EXIT()
        )),

      TestCase("JALR_with_offset", "JALR with base + offset",
        Program.asm(
          LA(1, jalrOffTarget),
          ADDI().RS1(1).RD(1).IMM(-8),
          JALR().RD(2).RS1(1).IMM(8),
          LI(5, 0xDEAD),
          jalrOffTarget,
          ORI().RS1(0).RD(3).IMM(88),
          EXIT()
        ))
    )
  }

  // ==================== Load/Store ====================

  private def loadStore(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("LW_basic", "Load word from memory",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LW().RS1(1).RD(2).IMM(0),
        EXIT()
      ).dataAt(0x10L, Array(0x78, 0x56, 0x34, 0x12))),

    TestCase("LW_with_offset", "Load word with offset",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LW().RS1(1).RD(2).IMM(4),
        EXIT()
      ).dataAt(0x14L, Array(0xef.toByte, 0xcd.toByte, 0xab.toByte, 0x89.toByte))),

    TestCase("LB_signExtend", "Load byte with sign extension",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LB().RS1(1).RD(2).IMM(0),
        EXIT()
      ).dataAt(0x10L, Array(0x80.toByte))),

    TestCase("LBU_zeroExtend", "Load byte unsigned",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LBU().RS1(1).RD(2).IMM(0),
        EXIT()
      ).dataAt(0x10L, Array(0x80.toByte))),

    TestCase("LH_signExtend", "Load halfword with sign extension",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LH().RS1(1).RD(2).IMM(0),
        EXIT()
      ).dataAt(0x10L, Array(0x00, 0x80.toByte))),

    TestCase("LHU_zeroExtend", "Load halfword unsigned",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x10),
        LHU().RS1(1).RD(2).IMM(0),
        EXIT()
      ).dataAt(0x10L, Array(0x00, 0x80.toByte))),

    TestCase("SW_basic", "Store word to memory",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x100),
        LI(2, 0x12345678L),
        SW().RS1(1).RS2(2).IMM(0),
        LW().RS1(1).RD(3).IMM(0),
        EXIT()
      )),

    TestCase("SH_basic", "Store halfword to memory",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x100),
        LI(2, 0x1234),
        SH().RS1(1).RS2(2).IMM(0),
        LHU().RS1(1).RD(3).IMM(0),
        EXIT()
      )),

    TestCase("SB_basic", "Store byte to memory",
      Program.asm(
        ADDI().RS1(0).RD(1).IMM(0x100),
        ADDI().RS1(0).RD(2).IMM(0xAB),
        SB().RS1(1).RS2(2).IMM(0),
        LBU().RS1(1).RD(3).IMM(0),
        EXIT()
      ))
  )

  // ==================== Warp 控制 ====================

  private def warpCtrl(cp: YavgCoreParam): List[TestCase] = {
    val fullMask = fullThreadMask(cp)
    val half = cp.threadNumPerWarp / 2

    val elseBlock = Label("else")
    val joinBlock = Label("join")
    val noDvgJoin = Label("join")
    val loopHeader = Label("loop")
    val loopExit = Label("exit")
    val barEntry = Label("bar_entry")

    List(
      TestCase("TMC_basic", "Set thread mask",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          ORI().RS1(0).RD(2).IMM(1),
          TMC().RS1(2),
          EXIT()
        )),

      TestCase("SPLIT_JOIN_full_diverge", "Full divergence with SPLIT/JOIN",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(CSR.GID).RD(10),
          ADDI().RS1(0).RD(12).IMM(half),
          SLT().RS1(10).RS2(12).RD(11),
          LA(4, elseBlock),
          SPLIT().RS1(11).RS2(4).RD(5),
          ORI().RS1(0).RD(6).IMM(100),
          JAL().RD(0).TO(joinBlock),
          elseBlock,
          ORI().RS1(0).RD(6).IMM(200),
          joinBlock,
          JOIN().RS1(5),
          ORI().RS1(0).RD(7).IMM(999),
          EXIT()
        )),

      TestCase("SPLIT_JOIN_no_diverge", "No divergence path",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          ADDI().RS1(0).RD(11).IMM(1),
          LA(4, noDvgJoin),
          SPLIT().RS1(11).RS2(4).RD(5),
          ORI().RS1(0).RD(6).IMM(100),
          noDvgJoin,
          JOIN().RS1(5),
          ORI().RS1(0).RD(7).IMM(999),
          EXIT()
        )),

      TestCase("PRED_reduce_and_restore", "PRED reduces active threads and restores fallback on all-false",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(2),
          CSRRS().RS1(0).IMM(CSR.TID).RD(3),
          ADDI().RS1(0).RD(4).IMM(half),
          SLT().RS1(3).RS2(4).RD(5),
          PRED().RS1(5).RS2(2).NEG(0),
          ORI().RS1(0).RD(6).IMM(100),
          ADDI().RS1(0).RD(5).IMM(0),
          PRED().RS1(5).RS2(2).NEG(0),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(7),
          ORI().RS1(0).RD(8).IMM(200),
          EXIT()
        )),

      TestCase("PRED_neg_reduce_and_restore", "PRED(neg=1) keeps cond==0 threads and restores fallback on all-true",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(2),
          CSRRS().RS1(0).IMM(CSR.TID).RD(3),
          ADDI().RS1(0).RD(4).IMM(half),
          SLT().RS1(3).RS2(4).RD(5),
          PRED().RS1(5).RS2(2).NEG(1),
          ORI().RS1(0).RD(6).IMM(111),
          ADDI().RS1(0).RD(5).IMM(1),
          PRED().RS1(5).RS2(2).NEG(1),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(7),
          ORI().RS1(0).RD(8).IMM(222),
          EXIT()
        )),

      TestCase("PRED_all_false_immediate_restore", "PRED with all threads false keeps fallback mask intact",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(2),
          ADDI().RS1(0).RD(5).IMM(0),
          PRED().RS1(5).RS2(2).NEG(0),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(7),
          ORI().RS1(0).RD(8).IMM(333),
          EXIT()
        )),

      TestCase("PRED_multi_iter_divergent_loop", "Divergent loop where each thread runs tid+1 iterations",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(2),
          CSRRS().RS1(0).IMM(CSR.TID).RD(3),
          ADDI().RS1(3).RD(3).IMM(1),
          ADDI().RS1(0).RD(4).IMM(0),
          loopHeader,
          SLT().RS1(0).RS2(3).RD(5),
          PRED().RS1(5).RS2(2).NEG(0),
          BEQ().RS1(5).RS2(0).TO(loopExit),
          ADDI().RS1(4).RD(4).IMM(10),
          ADDI().RS1(3).RD(3).IMM(-1),
          JAL().RD(0).TO(loopHeader),
          loopExit,
          CSRRS().RS1(0).IMM(CSR.TMASK).RD(7),
          ADDI().RS1(4).RD(8).IMM(1),
          EXIT()
        )),

      TestCase("BAR_sync", "Barrier synchronization",
        Program.asm(
          ORI().RS1(0).RD(1).IMM(2),
          LA(2, barEntry),
          WSPAWN().RS1(1).RS2(2),
          barEntry,
          ADDI().RS1(0).RD(5).IMM(0),
          ADDI().RS1(0).RD(6).IMM(2),
          BAR().RS1(5).RS2(6),
          ORI().RS1(0).RD(3).IMM(42),
          EXIT()
        ))
    )
  }

  // ==================== 其他指令 ====================

  private def other(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("LUI_basic", "Load upper immediate",
      Program.asm(
        LUI().RD(1).IMM(0x12345),
        EXIT()
      )),

    TestCase("AUIPC_basic", "Add upper immediate to PC",
      Program.asm(
        AUIPC().RD(1).IMM(0x1),
        EXIT()
      )),

    TestCase("FENCE_basic", "Fence instruction",
      Program.asm(
        FENCE(),
        EXIT()
      )),

    TestCase("CSRRS_threadId", "Read thread ID CSR",
      Program.asm(
        CSRRS().RS1(0).IMM(CSR.GID).RD(1),
        EXIT()
      )),

    TestCase("CSRRS_warpId", "Read warp ID CSR",
      Program.asm(
        CSRRS().RS1(0).IMM(CSR.WID).RD(1),
        EXIT()
      )),

    TestCase("CSRRS_tmask", "Read active thread mask CSR",
      Program.asm(
        ORI().RS1(0).RD(2).IMM(fullThreadMask(cp)),
        TMC().RS1(2),
        CSRRS().RS1(0).IMM(CSR.TMASK).RD(1),
        EXIT()
      ))
  )
}
