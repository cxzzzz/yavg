package yavg.test.cases

import yavg.YavgTopParam
import yavg.isa.Yavg._
import Asm._

/** 功能定向测试用例 */
object FuncDirectedCases {

  /** 内存访问测试 - 测试所有内存区域 */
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

  /** CSR 寄存器访问测试 */
  def csrAccess(cp: YavgTopParam): TestCase =
    TestCase(
      name = "csr_access_all",
      description = "Test all CSR registers",
      program = Program.asm(
        CSRRS().RS1(0).IMM(CSR.TID).RD(1),
        CSRRS().RS1(0).IMM(CSR.WID).RD(2),
        CSRRS().RS1(0).IMM(CSR.GID).RD(3),
        CSRRS().RS1(0).IMM(CSR.TMASK).RD(4),
        EXIT()
      )
    )

  /** 多 warp 协作测试 */
  def multiWarp(tp: YavgTopParam): TestCase = {
    val worker = Label("worker")
    TestCase(
      name = "multi_warp_basic",
      description = "Test multi-warp execution",
      program = Program.asm(
        ORI().RS1(0).RD(1).IMM(tp.socketParam.coreParam.warpNum),
        LA(2, worker),
        WSPAWN().RS1(1).RS2(2),
        ORI().RS1(0).RD(3).IMM(42),
        EXIT(),
        worker,
        ORI().RS1(0).RD(4).IMM(99),
        EXIT()
      )
    )
  }

  /** 所有功能测试用例 */
  def all(tp: YavgTopParam): List[TestCase] = List(
    memAccess(tp),
    csrAccess(tp),
    multiWarp(tp)
  )
}
