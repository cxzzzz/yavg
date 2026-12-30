package yavg.test.cases

import spinal.lib.bus.misc.SizeMapping
import yavg.isa.Yavg._
import Asm._

object FuncDirectedCases {

  /** Minimal program for JTAG load + readback smoke across SoC and Tang Console targets. */
  val jtagSmoke: TestCase = TestCase(
    name = "jtag_loader_smoke",
    description = "Load code and data over JTAG with readback verification",
    program = Program.empty
      .codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x20),
        LW().RS1(1).RD(2).IMM(0),
        ADDI().RS1(2).RD(3).IMM(1),
        EXIT()
      )
      .dataAt(0x20L, Array(0x78, 0x56, 0x34, 0x12))
  )

  /** Exercises read/write boundaries across global, local, and shared memory regions.
    * Writes all boundary addresses before reading back to catch cross-region aliasing.
    */
  def memAccess(
      globalMem: SizeMapping,
      localMem: SizeMapping,
      sharedMem: SizeMapping
  ): TestCase = {
    val probes = Seq(
      (globalMem.base.toLong, 0xdeadbeefL),
      (globalMem.base.toLong + globalMem.size.toLong - 4, 0xfacefeedL),
      (localMem.base.toLong, 0x12345678L),
      (localMem.base.toLong + localMem.size.toLong - 4, 0x87654321L),
      (sharedMem.base.toLong, 0x13579bdfL),
      (sharedMem.base.toLong + sharedMem.size.toLong - 4, 0x9bdf1357L)
    )

    val writes: Seq[AsmItem] = probes.flatMap { case (addr, data) =>
      Seq(LI(2, addr), LI(3, data), SW().RS1(2).IMM(0).RS2(3))
    }
    val reads: Seq[AsmItem] = probes.flatMap { case (addr, _) =>
      Seq(LI(2, addr), LW().RS1(2).IMM(0).RD(4))
    }

    TestCase(
      name = "mem_access_all_regions",
      description = "Test memory access across all regions",
      program = Program.asm(
        ORI().RS1(0).RD(1).IMM(1),
        TMC().RS1(1),
        writes,
        reads,
        EXIT()
      )
    )
  }
}
