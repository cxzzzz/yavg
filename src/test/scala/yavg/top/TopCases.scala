package yavg.top

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.{YavgSocketParam, YavgTopParam}
import yavg.emu.{CoreEmulator, TopEmulator}
import yavg.isa.Yavg._
import yavg.isa.{Instruction, YavgCoreContext, YavgTopContext}
import yavg.rtl.{YavgSocket, YavgTop}
import yavg.rtl.core.YavgCore
import yavg.test.kernel.{TopBinKernelTestbench, TopDirectInstrKernelTestbench, TopSingleKernelTestbench}

class TopCases extends AnyFlatSpec with Matchers {

  "default config random single instr " should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("randomSingleInstr"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val tb = new TopSingleKernelTestbench(hw, emu)
    //TODO: not support branch/jump/load/store instr(which may cause random mem access)
    val instrs = tb.supportedInstrs.filterNot(instr =>
      instr.isInstanceOf[JAL] || instr.isInstanceOf[JALR] || instr.isInstanceOf[BType]
      ||  instr.isInstanceOf[Load] || instr.isInstanceOf[Store]
    )
    tb.run(1_000_000_000, instrs = instrs)
  }

  "default config global mem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("globalMemRW"),
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    val tb = new TopDirectInstrKernelTestbench(hw, emu)

    val gmBase = tp.globalMemMap.base
    val gmSize = tp.globalMemMap.size

    val lmBase = tp.localMemMap.base
    val lmSize = tp.localMemMap.size

    val smBase = tp.socketParam.sharedMemMap.base
    val smSize = tp.socketParam.sharedMemMap.size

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
        1_000_000_000,
        Map(0L -> (genWarpInitInstrs()
              ++ accessMemSeq(gmBase.toLong, 0xdeadbeefL)
              ++ accessMemSeq((gmBase + gmSize - 4).toLong, 0xfacefeedL)
              ++ accessMemSeq(lmBase.toLong, 0x12345678L)
              ++ accessMemSeq((lmBase + lmSize - 4).toLong, 0x87654321L)
              ++ accessMemSeq(smBase.toLong, 0x13579BDFL)
              ++ accessMemSeq((smBase + smSize - 4).toLong, 0x9BDF1357L)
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
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu).withBinFile(
      "src/test/c/kernel/transpose/build/transpose.bin", 0
    ).run(100_000_000_000L)
  }

  "default config vectorAdd kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("vectorAddKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu).withBinFile(
      "src/test/c/kernel/vector_add/build/vector_add.bin", 0
    ).run(100_000_000_000L)
  }

  "default config sharedMemoryReduction kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemoryReductionKernel")
  ) in {
    val tp = new YavgTopParam()
    def hw = new YavgTop(tp, YavgCore.default)
    def emu = new TopEmulator(new YavgTopContext(tp))

    new TopBinKernelTestbench(hw, emu).withBinFile(
      "src/test/c/kernel/shared_memory_reduction/build/shared_memory_reduction.bin", 0
    ).run(8_000_000_000L)
  }

}