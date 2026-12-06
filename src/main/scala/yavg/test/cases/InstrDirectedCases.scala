package yavg.test.cases

import yavg.YavgCoreParam
import yavg.isa.Yavg._
import TestInfra._

/** 指令定向测试用例 */
object InstrDirectedCases {

  def all(cp: YavgCoreParam): List[TestCase] =
    arith(cp) ++ branch(cp) ++ jump(cp) ++ loadStore(cp) ++ warpCtrl(cp) ++ other(cp)

  // ==================== 算术指令 ====================

  private def arith(cp: YavgCoreParam): List[TestCase] = List(
    // R-Type 基本功能
    TestCase("ADD_basic", "x3 = 5 + 3",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(0).RD(2).IMM(3),
        ADD().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("ADD_overflow", "32-bit wrap around",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xfff),
        ADDI().RS1(0).RD(2).IMM(1),
        ADD().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("SUB_basic", "x3 = 10 - 3",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(10),
        ADDI().RS1(0).RD(2).IMM(3),
        SUB().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("SLL_basic", "x3 = 1 << 4",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1),
        ADDI().RS1(0).RD(2).IMM(4),
        SLL().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("SRL_basic", "x3 = 16 >> 2",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(16),
        ADDI().RS1(0).RD(2).IMM(2),
        SRL().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("SRA_basic", "Arithmetic right shift of negative",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xff0),  // -16
        ADDI().RS1(0).RD(2).IMM(2),
        SRA().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("SLT_basic", "Signed less than",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(-1),  // -1
        ADDI().RS1(0).RD(2).IMM(1),
        SLT().RS1(1).RS2(2).RD(3),     // -1 < 1 → 1
        exit
      )),

    TestCase("SLTU_basic", "Unsigned less than",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xff0),  // large unsigned
        ADDI().RS1(0).RD(2).IMM(1),
        SLTU().RS1(1).RS2(2).RD(3),     // large > 1 → 0
        exit
      )),

    TestCase("XOR_basic", "x3 = 0xFF ^ 0x0F",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0xFF),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        XOR().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("OR_basic", "x3 = 0xF0 | 0x0F",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0xF0),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        OR().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("AND_basic", "x3 = 0xFF & 0x0F",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0xFF),
        ADDI().RS1(0).RD(2).IMM(0x0F),
        AND().RS1(1).RS2(2).RD(3),
        exit
      )),

    // M-Type
    TestCase("MUL_basic", "x3 = 6 * 7",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(6),
        ADDI().RS1(0).RD(2).IMM(7),
        MUL().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("MULH_basic", "High 32 bits of signed multiply",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0x80000),  // 0x80000000
        LUI().RD(2).IMM(0x80000),  // 0x80000000
        MULH().RS1(1).RS2(2).RD(3),
        exit
      )),

    // DIV-Type 边界测试
    TestCase("DIV_basic", "x3 = 123 / 7",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(7),
        DIV().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("DIV_by_zero", "Division by zero returns -1",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        DIV().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("DIV_overflow", "MIN_INT / -1 returns MIN_INT",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0x80000),  // MIN_INT
        ADDI().RS1(0).RD(2).IMM(-1),
        DIV().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("DIVU_by_zero", "Unsigned division by zero",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        DIVU().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("REM_basic", "x3 = 123 % 7",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(7),
        REM().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("REM_by_zero", "Remainder by zero returns dividend",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        REM().RS1(1).RS2(2).RD(3),
        exit
      )),

    TestCase("REMU_by_zero", "Unsigned remainder by zero",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(123),
        ADDI().RS1(0).RD(2).IMM(0),
        REMU().RS1(1).RS2(2).RD(3),
        exit
      )),

    // I-Type
    TestCase("ADDI_basic", "x2 = x1 + 100",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(1).RD(2).IMM(100),
        exit
      )),

    TestCase("ADDI_negative", "ADDI with negative immediate",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(100),
        ADDI().RS1(1).RD(2).IMM(-50),
        exit
      )),

    TestCase("SLTI_basic", "Signed less than immediate",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(-1),
        SLTI().RS1(1).RD(2).IMM(0),  // -1 < 0 → 1
        exit
      )),

    // ShiftI
    TestCase("SLLI_basic", "x2 = 1 << 10",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1),
        SLLI().RS1(1).RD(2).IMM(10),
        exit
      )),

    TestCase("SLLI_zero", "Shift by 0",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x55),
        SLLI().RS1(1).RD(2).IMM(0),
        exit
      )),

    TestCase("SRLI_basic", "x2 = 1024 >> 5",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1024 >> 5),
        LUI().RD(1).IMM(0x1),  // 1024
        ORI().RS1(1).RD(1).IMM(0),
        SRLI().RS1(1).RD(2).IMM(5),
        exit
      )),

    TestCase("SRAI_basic", "Arithmetic right shift immediate",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xff0),  // -16
        SRAI().RS1(1).RD(2).IMM(2),
        exit
      ))
  )

  // ==================== 分支指令 ====================

  private def branch(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("BEQ_taken", "Branch taken when equal",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(0).RD(2).IMM(5),
        BEQ().RS1(1).RS2(2).IMM(4),      // branch to +16 if equal
        ORI().RS1(0).RD(3).IMM(1),       // not taken (skip)
        JAL().RD(0).IMM(2),               // skip taken marker
        ORI().RS1(0).RD(3).IMM(2),       // taken marker @ 0x18
        exit
      )),

    TestCase("BEQ_notTaken", "Branch not taken when not equal",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(0).RD(2).IMM(6),
        BEQ().RS1(1).RS2(2).IMM(2),
        ORI().RS1(0).RD(3).IMM(1),       // executed
        exit
      )),

    TestCase("BNE_taken", "Branch taken when not equal",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(5),
        ADDI().RS1(0).RD(2).IMM(6),
        BNE().RS1(1).RS2(2).IMM(4),
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).IMM(2),
        ORI().RS1(0).RD(3).IMM(2),
        exit
      )),

    TestCase("BLT_taken", "Branch if less than (signed)",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(-1),     // -1
        ADDI().RS1(0).RD(2).IMM(1),
        BLT().RS1(1).RS2(2).IMM(4),      // -1 < 1 → taken
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).IMM(2),
        ORI().RS1(0).RD(3).IMM(2),
        exit
      )),

    TestCase("BGE_taken", "Branch if greater or equal (signed)",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0),
        ADDI().RS1(0).RD(2).IMM(-1),
        BGE().RS1(1).RS2(2).IMM(4),      // 0 >= -1 → taken
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).IMM(2),
        ORI().RS1(0).RD(3).IMM(2),
        exit
      )),

    TestCase("BLTU_taken", "Branch if less than (unsigned)",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(1),
        LUI().RD(2).IMM(0xfffff),
        ORI().RS1(2).RD(2).IMM(0xfff),   // large unsigned
        BLTU().RS1(1).RS2(2).IMM(4),     // 1 < large → taken
        ORI().RS1(0).RD(3).IMM(1),
        JAL().RD(0).IMM(2),
        ORI().RS1(0).RD(3).IMM(2),
        exit
      )),

    TestCase("BGEU_notTaken", "Branch if greater or equal (unsigned)",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0xfffff),
        ORI().RS1(1).RD(1).IMM(0xfff),   // large unsigned
        ADDI().RS1(0).RD(2).IMM(1),
        BGEU().RS1(1).RS2(2).IMM(2),     // large >= 1 → taken
        ORI().RS1(0).RD(3).IMM(99),      // not taken
        exit
      ))
  )

  // ==================== 跳转指令 ====================

  private def jump(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("JAL_forward", "JAL forward jump, RD = PC + 4",
      Program.empty
        .codeAt(0L)(
          (Seq(JAL().RD(1).IMM(18))   // jump to 0x24 (4 + 4*8/2 = 4 + 16 = 20? No: offset*2 = target)
            ++ loadImmediate(0xDEAD, 5)   // fall-through (skip), each is 8 bytes
            ++ loadImmediate(0xDEAD, 5)
            ++ loadImmediate(0xDEAD, 5)
            ++ loadImmediate(0xDEAD, 5)): _*   // 4 * 8 = 32 bytes, target at 0x24
        )
        .codeAt(0x24L)(
          ORI().RS1(0).RD(2).IMM(42),       // jump target
          exit
        )),

    TestCase("JAL_backward", "JAL backward jump",
      Program.empty
        .codeAt(0L)(
          ORI().RS1(0).RD(3).IMM(99),       // before jump
          exit
        )
        .codeAt(0x20L)(
          (Seq(JAL().RD(1).IMM(-0x20 / 2))   // jump back to 0
            ++ loadImmediate(0xDEAD, 5)): _*    // should not execute
        )),

    TestCase("JALR_basic", "JALR register indirect jump",
      Program.empty
        .codeAt(0L)(
          (Seq(
            LUI().RD(1).IMM(0),               // target = 0x1C
            ORI().RS1(1).RD(1).IMM(0x1C),
            JALR().RD(2).RS1(1).IMM(0)
          ) ++ loadImmediate(0xDEAD, 5)       // fall-through (skip), each 8 bytes
            ++ loadImmediate(0xDEAD, 5)): _*   // total 16 bytes, ends at 0x1C
        )
        .codeAt(0x1CL)(
          ORI().RS1(0).RD(3).IMM(99),       // jump target
          exit
        )),

    TestCase("JALR_with_offset", "JALR with base + offset",
      Program.empty
        .codeAt(0L)(
          (Seq(
            LUI().RD(1).IMM(0),               // base = 0x18
            ORI().RS1(1).RD(1).IMM(0x18),
            JALR().RD(2).RS1(1).IMM(0x08)     // base + 0x08 = 0x20
          ) ++ loadImmediate(0xDEAD, 5)): _*    // 8 bytes, ends at 0x14
        )
        .codeAt(0x20L)(
          ORI().RS1(0).RD(3).IMM(88),
          exit
        ))
  )

  // ==================== Load/Store ====================

  private def loadStore(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("LW_basic", "Load word from memory",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),    // base addr
          LW().RS1(1).RD(2).IMM(0),         // load from 0x10
          exit
        )
        .dataAt(0x10L, Array(0x78, 0x56, 0x34, 0x12))),

    TestCase("LW_with_offset", "Load word with offset",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),
          LW().RS1(1).RD(2).IMM(4),         // load from 0x14
          exit
        )
        .dataAt(0x14L, Array(0xef.toByte, 0xcd.toByte, 0xab.toByte, 0x89.toByte))),

    TestCase("LB_signExtend", "Load byte with sign extension",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),
          LB().RS1(1).RD(2).IMM(0),
          exit
        )
        .dataAt(0x10L, Array(0x80.toByte))),  // 0x80 → sign extend

    TestCase("LBU_zeroExtend", "Load byte unsigned",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),
          LBU().RS1(1).RD(2).IMM(0),
          exit
        )
        .dataAt(0x10L, Array(0x80.toByte))),  // 0x80 → zero extend

    TestCase("LH_signExtend", "Load halfword with sign extension",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),
          LH().RS1(1).RD(2).IMM(0),
          exit
        )
        .dataAt(0x10L, Array(0x00, 0x80.toByte))),

    TestCase("LHU_zeroExtend", "Load halfword unsigned",
      Program.empty
        .codeAt(0L)(
          ADDI().RS1(0).RD(1).IMM(0x10),
          LHU().RS1(1).RD(2).IMM(0),
          exit
        )
        .dataAt(0x10L, Array(0x00, 0x80.toByte))),

    TestCase("SW_basic", "Store word to memory",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x100),     // base addr (avoid code region)
        LUI().RD(2).IMM(0x12345),
        ORI().RS1(2).RD(2).IMM(0x678),      // data
        SW().RS1(1).RS2(2).IMM(0),
        LW().RS1(1).RD(3).IMM(0),           // read back
        exit
      )),

    TestCase("SH_basic", "Store halfword to memory",
      Program.empty.codeAt(0L)(
        (Seq(ADDI().RS1(0).RD(1).IMM(0x100))  // base addr (avoid code region)
          ++ loadImmediate(0x1234, 2)
          ++ Seq(
            SH().RS1(1).RS2(2).IMM(0),
            LHU().RS1(1).RD(3).IMM(0),
            exit
          )): _*
      )),

    TestCase("SB_basic", "Store byte to memory",
      Program.empty.codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x100),     // base addr (avoid code region)
        ADDI().RS1(0).RD(2).IMM(0xAB),
        SB().RS1(1).RS2(2).IMM(0),
        LBU().RS1(1).RD(3).IMM(0),
        exit
      ))
  )

  // ==================== Warp 控制 ====================

  private def warpCtrl(cp: YavgCoreParam): List[TestCase] = {
    val fullMask = fullThreadMask(cp)
    val half = cp.threadNumPerWarp / 2

    List(
      TestCase("TMC_basic", "Set thread mask",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          ORI().RS1(0).RD(2).IMM(1),
          TMC().RS1(2),
          exit
        )),

      TestCase("SPLIT_JOIN_full_diverge", "Full divergence with SPLIT/JOIN",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(0xF14).RD(10),     // thread ID
          ADDI().RS1(0).RD(12).IMM(half),
          SLT().RS1(10).RS2(12).RD(11),          // threadID < half
          ADDI().RS1(0).RD(4).IMM(10 * 4),       // elsePC
          SPLIT().RS1(11).RS2(4).RD(5),
          ORI().RS1(0).RD(6).IMM(100),           // then marker
          JAL().RD(0).IMM(4),
          ORI().RS1(0).RD(6).IMM(200),           // else marker
          JOIN().RS1(5),
          ORI().RS1(0).RD(7).IMM(999),           // after join
          exit
        )),

      TestCase("SPLIT_JOIN_no_diverge", "No divergence path",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          ADDI().RS1(0).RD(11).IMM(1),           // all threads: cond = 1
          ADDI().RS1(0).RD(4).IMM(6 * 4),
          SPLIT().RS1(11).RS2(4).RD(5),
          ORI().RS1(0).RD(6).IMM(100),
          JOIN().RS1(5),
          ORI().RS1(0).RD(7).IMM(999),
          exit
        )),

      TestCase("PRED_reduce_and_restore", "PRED reduces active threads and restores fallback on all-false",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(0xCC4).RD(2),       // saved tmask = fullMask
          CSRRS().RS1(0).IMM(0xCC0).RD(3),       // tid in warp
          ADDI().RS1(0).RD(4).IMM(half),
          SLT().RS1(3).RS2(4).RD(5),             // cond = tid < half
          PRED().RS1(5).RS2(2).NEG(0),           // keep tid < half
          ORI().RS1(0).RD(6).IMM(100),           // only tid < half execute
          ADDI().RS1(0).RD(5).IMM(0),            // all active threads cond = 0
          PRED().RS1(5).RS2(2).NEG(0),           // all false -> restore fullMask
          CSRRS().RS1(0).IMM(0xCC4).RD(7),       // verify restored tmask == fullMask
          ORI().RS1(0).RD(8).IMM(200),           // all threads execute
          exit
        )),

      TestCase("PRED_neg_reduce_and_restore", "PRED(neg=1) keeps cond==0 threads and restores fallback on all-true",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(0xCC4).RD(2),       // saved tmask = fullMask
          CSRRS().RS1(0).IMM(0xCC0).RD(3),       // tid in warp
          ADDI().RS1(0).RD(4).IMM(half),
          SLT().RS1(3).RS2(4).RD(5),             // exit_cond = tid < half
          PRED().RS1(5).RS2(2).NEG(1),           // keep tid >= half (exit_cond == 0)
          ORI().RS1(0).RD(6).IMM(111),           // only tid >= half execute
          ADDI().RS1(0).RD(5).IMM(1),            // all active threads exit_cond = 1
          PRED().RS1(5).RS2(2).NEG(1),           // all true -> restore fullMask
          CSRRS().RS1(0).IMM(0xCC4).RD(7),       // verify restored tmask == fullMask
          ORI().RS1(0).RD(8).IMM(222),           // all threads execute
          exit
        )),

      TestCase("PRED_all_false_immediate_restore", "PRED with all threads false keeps fallback mask intact",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(fullMask),
          TMC().RS1(1),
          CSRRS().RS1(0).IMM(0xCC4).RD(2),       // saved tmask
          ADDI().RS1(0).RD(5).IMM(0),            // all false
          PRED().RS1(5).RS2(2).NEG(0),           // immediately restore saved tmask
          CSRRS().RS1(0).IMM(0xCC4).RD(7),       // verify tmask still fullMask
          ORI().RS1(0).RD(8).IMM(333),
          exit
        )),

      TestCase("PRED_multi_iter_divergent_loop", "Divergent loop where each thread runs tid+1 iterations",
        Program.empty.codeAt(0L)(
          // 0: activate all threads in warp
          ORI().RS1(0).RD(1).IMM(fullMask),
          // 1: tmc fullMask
          TMC().RS1(1),
          // 2: r2 = saved tmask
          CSRRS().RS1(0).IMM(0xCC4).RD(2),
          // 3: r3 = tid in warp (remaining iterations = tid + 1)
          CSRRS().RS1(0).IMM(0xCC0).RD(3),
          // 4: r3 = tid + 1
          ADDI().RS1(3).RD(3).IMM(1),
          // 5: r4 = accumulator = 0
          ADDI().RS1(0).RD(4).IMM(0),
          // 6 (loop header): r5 = (0 < r3) i.e. r3 > 0
          SLT().RS1(0).RS2(3).RD(5),
          // 7: pred r5, r2  (mute threads with r3==0; when all finish, restore fullMask)
          PRED().RS1(5).RS2(2).NEG(0),
          // 8: if r5 == 0, jump +4 instrs (+16 bytes -> IMM=8) to 12 (loop exit)
          BEQ().RS1(5).RS2(0).IMM(8),
          // 9 (body): r4 += 10
          ADDI().RS1(4).RD(4).IMM(10),
          // 10: r3 -= 1
          ADDI().RS1(3).RD(3).IMM(-1),
          // 11: jump back -5 instrs (-20 bytes -> IMM=-10) to 6 (loop header)
          JAL().RD(0).IMM(-10),
          // 12 (exit): all threads active again! write post-loop marker and read tmask
          CSRRS().RS1(0).IMM(0xCC4).RD(7),
          // 13: post-loop work by all threads
          ADDI().RS1(4).RD(8).IMM(1),
          // 14: exit
          exit
        )),

      TestCase("BAR_sync", "Barrier synchronization",
        Program.empty.codeAt(0L)(
          ORI().RS1(0).RD(1).IMM(2),             // spawn 2 warps
          ADDI().RS1(0).RD(2).IMM(12),
          WSPAWN().RS1(1).RS2(2),
          ADDI().RS1(0).RD(5).IMM(0),            // barrier id
          ADDI().RS1(0).RD(6).IMM(2),            // barrier size
          BAR().RS1(5).RS2(6),
          ORI().RS1(0).RD(3).IMM(42),
          exit
        ))
    )
  }

  // ==================== 其他指令 ====================

  private def other(cp: YavgCoreParam): List[TestCase] = List(
    TestCase("LUI_basic", "Load upper immediate",
      Program.empty.codeAt(0L)(
        LUI().RD(1).IMM(0x12345),
        exit
      )),

    TestCase("AUIPC_basic", "Add upper immediate to PC",
      Program.empty.codeAt(0L)(
        AUIPC().RD(1).IMM(0x1),
        exit
      )),

    TestCase("FENCE_basic", "Fence instruction",
      Program.empty.codeAt(0L)(
        FENCE(),
        exit
      )),

    TestCase("CSRRS_threadId", "Read thread ID CSR",
      Program.empty.codeAt(0L)(
        CSRRS().RS1(0).IMM(0xF14).RD(1),     // thread ID
        exit
      )),

    TestCase("CSRRS_warpId", "Read warp ID CSR",
      Program.empty.codeAt(0L)(
        CSRRS().RS1(0).IMM(0xCC1).RD(1),     // warp ID
        exit
      )),

    TestCase("CSRRS_tmask", "Read active thread mask CSR",
      Program.empty.codeAt(0L)(
        ORI().RS1(0).RD(2).IMM(fullThreadMask(cp)),
        TMC().RS1(2),
        CSRRS().RS1(0).IMM(0xCC4).RD(1),     // active thread mask
        exit
      ))
  )
}
