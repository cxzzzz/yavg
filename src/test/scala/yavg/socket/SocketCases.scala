package yavg.test.kernel.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.isa.Yavg.{ADDI, BType, JAL, JALR, LUI, LW, ORI, SW, TMC}
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.{CoalescedLoadStorePlugin, LoadStoreService}
import yavg.rtl.core.issue.scoreboard.EntryBasedWarpScoreboardPlugin
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.emu.CoreEmulator
import yavg.test.kernel.{CoreBinKernelTestbench, SocketBinKernelTestbench, SocketDirectInstrKernelTestbench, SocketSingleKernelTestbench}

import scala.+:

class SocketCases extends AnyFlatSpec with Matchers {

  "default config random single instr " should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("randomSingleInstr"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val tb = new SocketSingleKernelTestbench(hw, emu)
    //TODO: not support branch/jump instr
    val instrs = tb.supportedInstrs.filterNot(instr => instr.isInstanceOf[JAL] || instr.isInstanceOf[JALR] || instr.isInstanceOf[BType])
    tb.run(10_000_000, instrs = instrs)
  }

  "default config sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    val smBase = sp.sharedMemMap.base
    val smSize = sp.sharedMemMap.size

    val tb = new SocketDirectInstrKernelTestbench(hw, emu)

    val addr = smBase + (16+12)

    def accessMemSeq(addr:Long, data:Long):Seq[Instruction] = {
      val addrOffset = (addr >> 11) & 0x1
      val dataOffset = (data >> 11) & 0x1
      Seq(
        LUI().IMM((addr >> 12) + addrOffset).RD(2),
        ADDI().RS1(2).IMM(addr & 0xFFF).RD(2),
        LUI().IMM((data >>> 12) + dataOffset).RD(3),
        ADDI().RS1(3).IMM(data & 0xFFF).RD(3),
        SW().RS1(2).IMM(0).RS2(3),
        LW().RS1(2).IMM(0).RD(4),
      )
    }

    {
      import tb._
      tb.run(
        1000_000,
        Map(0L -> (genWarpInitInstrs()
          ++ accessMemSeq(smBase.toLong, 0xdeadbeefL)
          ++ accessMemSeq((smBase + smSize - 4).toLong, 0xfacefeedL)
          :+ TMC().RS1(0)
          )
        ),
        default = null
      )
    }
  }

  "default config transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("transposeKernel")
  ) in {
    val sp = new YavgSocketParam()
    def hw = new YavgSocket(sp, YavgCore.default)
    def emu = new CoreEmulator(new YavgCoreContext(sp.coreParam))

    new SocketBinKernelTestbench(hw, emu).withBinFile(
      "src/test/c/kernel/transpose/build/transpose.bin", 0
    ).run(10_000_000)
  }

}
