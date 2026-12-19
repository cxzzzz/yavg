package yavg.test.cases

import yavg.YavgTopParam
import yavg.isa.Yavg._
import Asm._

object FuncDirectedCases {

  /** Exercises read/write boundaries across global, local, and shared memory regions. */
  def memAccess(tp: YavgTopParam): TestCase = {
    val gmBase = tp.globalMemMap.base.toLong
    val gmSize = tp.globalMemMap.size.toLong
    val lmBase = tp.localMemMap.base.toLong
    val lmSize = tp.localMemMap.size.toLong
    val smBase = tp.socketParam.sharedMemMap.base.toLong
    val smSize = tp.socketParam.sharedMemMap.size.toLong

    def accessMem(addr: Long, data: Long): Seq[AsmItem] = Seq(
      LI(2, addr),
      LI(3, data),
      SW().RS1(2).IMM(0).RS2(3),
      LW().RS1(2).IMM(0).RD(4)
    )

    TestCase(
      name = "mem_access_all_regions",
      description = "Test memory access across all regions",
      program = Program.asm(
        ORI().RS1(0).RD(1).IMM(1),
        TMC().RS1(1),
        accessMem(gmBase, 0xdeadbeefL),
        accessMem(gmBase + gmSize - 4, 0xfacefeedL),
        accessMem(lmBase, 0x12345678L),
        accessMem(lmBase + lmSize - 4, 0x87654321L),
        accessMem(smBase, 0x13579BDFL),
        accessMem(smBase + smSize - 4, 0x9BDF1357L),
        EXIT()
      )
    )
  }
}
