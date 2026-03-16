package yavg.test.kernel.base

import yavg.YavgTopParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import TestInfra._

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

    def accessMem(addr: Long, data: Long): Seq[Instruction] =
      loadImmediate(addr, 2) ++
      loadImmediate(data, 3) ++
      Seq(SW().RS1(2).IMM(0).RS2(3), LW().RS1(2).IMM(0).RD(4))

    TestCase(
      name = "mem_access_all_regions",
      description = "Test memory access across all regions",
      program = Program.empty.instrAt(0L)(
        (Seq(
          ORI().RS1(0).RD(1).IMM(1),
          TMC().RS1(1)
        ) ++ accessMem(gmBase, 0xdeadbeefL)
          ++ accessMem(gmBase + gmSize - 4, 0xfacefeedL)
          ++ accessMem(lmBase, 0x12345678L)
          ++ accessMem(lmBase + lmSize - 4, 0x87654321L)
          ++ accessMem(smBase, 0x13579BDFL)
          ++ accessMem(smBase + smSize - 4, 0x9BDF1357L)
          :+ exit): _*
      )
    )
  }

  /** CSR 寄存器访问测试 */
  def csrAccess(cp: YavgTopParam): TestCase =
    TestCase(
      name = "csr_access_all",
      description = "Test all CSR registers",
      program = Program.empty.instrAt(0L)(
        CSRRS().RS1(0).IMM(0xCC0).RD(1),   // thread ID in warp
        CSRRS().RS1(0).IMM(0xCC1).RD(2),   // warp ID
        CSRRS().RS1(0).IMM(0xF14).RD(3),   // global thread ID
        exit
      )
    )

  /** 多 warp 协作测试 */
  def multiWarp(tp: YavgTopParam): TestCase =
    TestCase(
      name = "multi_warp_basic",
      description = "Test multi-warp execution",
      program = Program.empty.instrAt(0L)(
        ORI().RS1(0).RD(1).IMM(tp.socketParam.coreParam.warpNum),
        ADDI().RS1(0).RD(2).IMM(20),
        WSPAWN().RS1(1).RS2(2),
        ORI().RS1(0).RD(3).IMM(42),
        exit
      ).instrAt(20L)(
        ORI().RS1(0).RD(4).IMM(99),
        exit
      )
    )

  /** 所有功能测试用例 */
  def all(tp: YavgTopParam): List[TestCase] = List(
    memAccess(tp),
    csrAccess(tp),
    multiWarp(tp)
  )
}
