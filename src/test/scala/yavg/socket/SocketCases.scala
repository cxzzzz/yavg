package yavg.test.singlekernel.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.isa.Yavg.{ADDI, LUI, LW, ORI, SW, TMC}
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.isa.YavgCoreContext
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.sim.CoreSimulator
import yavg.test.singlekernel.core.CoreBinTestbench

class SocketCases extends AnyFlatSpec with Matchers {

  "default config random single instr " should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("randomSingleInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def sim = new CoreSimulator(new YavgCoreContext(sp.coreParam))

    new SocketSingleTestbench(hw, sim).run(10_000_000)
  }

  "default config sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def sim = new CoreSimulator(new YavgCoreContext(sp.coreParam))

    val smBase = sp.sharedMemMap.base
    val smSize = sp.sharedMemMap.size

    val tb = new SocketDirectInstrTestbench(hw, sim)

    val addr = smBase + (16+12)

    {
      import tb._
      tb.run(
        1000_000,
        Map(
          0L ->
            (genWarpInitInstrs() ++ Seq(
              LUI().IMM(addr >> 12).RD(2),
              ORI().RS1(2).IMM(addr & 0xFFF).RD(2),
              LUI().IMM((0xdeadbeef >>> 12) + 1).RD(3),
              ADDI().RS1(3).IMM(0xdeadbeefL & 0xFFF).RD(3),
              SW().RS1(2).IMM(0).RS2(3),
              LW().RS1(2).IMM(0).RD(4),
              TMC().RS1(0)
            ))
        ), default = null
      )
    }
  }

  "default config transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def sim = new CoreSimulator(new YavgCoreContext(sp.coreParam))

    new SocketBinTestbench(hw, sim).withBinFile(
      "src/test/c/kernel/transpose/build/transpose.bin", 0
    ).run(10_000_000)
  }

}
