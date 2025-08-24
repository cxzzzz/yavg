package yavg.test.core

import scribe.{Level, Logger}
import yavg.GlobalParam
import yavg.isa.Vortex.{ADD, ANDI, ORI, TMC, WarpCtrlInstr, XORI}
import yavg.isa.VortexSimContext
import yavg.rtl.core.Core
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer


class VortexCoreSingleInstrTestBench(coreGen: =>Core, golden: CoreSimulator[VortexSimContext]) extends VortexCoreTestbenchBase(coreGen, golden) {

  val instrs = compiledCore.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)
  val normalInstrs = instrs.filter(instr => !instr.isInstanceOf[WarpCtrlInstr])
  val gp = golden.gp

  def run(timeout:Long) = {
    for(instr <- normalInstrs){
      val randomInstr = InstrRandomizer.sample(instr)
      iCache.reset()
      iCache.setDefaultInstr(TMC().RS1(0))
      //init regfile
      iCache.addInstrs(
        (for(i <- 1 until gp.gpRegisterNum) yield {
        Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI()).RS1(i).RD(i))
      }).flatten)
      iCache.addInstrs(Seq(randomInstr))

      scribe.info(s"test instr: ${instr}")
      doSim(timeout, name = instr.getClass.getSimpleName)
    }
  }
}

object VortexCoreSingleInstrTestBench extends App {
  val gp = GlobalParam()
  scribe.Logger.root.withMinimumLevel(Level.Info).replace()
  val tb = new VortexCoreSingleInstrTestBench(new Core(gp), new CoreSimulator[VortexSimContext](gp, new VortexSimContext(gp), (warpId, context) => new WarpSimulator[VortexSimContext](warpId, context)))
  tb.run(10000)
}
