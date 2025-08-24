package yavg.test.core

import scribe.{Level, Logger}
import yavg.GlobalParam
import yavg.isa.Vortex.{ADD, ADDI, ANDI, ORI, TMC, WSPAWN, WarpCtrlInstr, XORI}
import yavg.isa.{Instruction, VortexSimContext}
import yavg.rtl.core.Core
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer
import org.scalacheck.Gen




class VortexCoreSingleInstrTestBench(coreGen: =>Core, golden: CoreSimulator[VortexSimContext]) extends VortexCoreTestbenchBase(coreGen, golden) {

  val instrs = compiledCore.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)
  val gp = golden.gp

  def genTestInstrs(instr:Instruction): Seq[Instruction] = {
    instr match {
      case instr: WarpCtrlInstr => instr match {
        case instr: WSPAWN => InstrRandomizer.sample(ADDI()).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12<<1) ::
          WSPAWN().RS1(1).RS2(2) :: InstrRandomizer.sample(ORI()) :: Nil
        case instr: TMC => InstrRandomizer.sample(ADDI()).RS1(0).RD(1) +: ADDI().RS1(0).RD(2).IMM(12<<1) +:
          WSPAWN().RS1(1).RS2(2) +: genRegInitInstrs() :+ InstrRandomizer.sample(TMC()) :+ InstrRandomizer.sample(ORI())
      }
      case instr => genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(InstrRandomizer.sample(instr))
    }
  }

  def genRegInitInstrs(): Seq[Instruction] = {
    val initInstrs = for(i <- 1 until gp.gpRegisterNum) yield {
      Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI()).RS1(i).RD(i))
    }
    initInstrs.flatten
  }
  def genWarpInitInstrs(): Seq[Instruction] = {
    Seq(
      ORI().RS1(0).RD(1).IMM(Gen.choose(1, (1 << 12)-1).retryUntil( _ % (BigInt(1) << gp.threadNumPerWarp) != 0).sample.get),
      TMC().RS1(1)
    )
  }

  def run(timeout:Long) = {
    for(instr <- instrs){
      iCache.reset()
      iCache.setDefaultInstr(TMC().RS1(0))

      val testSeq = genTestInstrs(instr)
      if(testSeq.nonEmpty){
        iCache.addInstrs(testSeq)
        scribe.info(s"test instr: ${instr}")
        doSim(timeout, name = instr.getClass.getSimpleName)
      } else {
        scribe.warn(s"skip test instr: ${instr}")
      }
    }
  }
}

object VortexCoreSingleInstrTestBench extends App {
  val gp = GlobalParam()
  scribe.Logger.root.withMinimumLevel(Level.Info).replace()
  val tb = new VortexCoreSingleInstrTestBench(new Core(gp), new CoreSimulator[VortexSimContext](gp, new VortexSimContext(gp), (warpId, context) => new WarpSimulator[VortexSimContext](warpId, context)))
  tb.run(10000)
}
