package yavg.test.core

import scribe.{Level, Logger}
import yavg.GlobalParam
import yavg.isa.Vortex._
import yavg.isa.{Instruction, VortexSimContext}
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer
import org.scalacheck.Gen

class VortexCoreBinTestbench(coreGen: =>VortexCore, golden: CoreSimulator[VortexSimContext]) extends VortexCoreTestbenchBase(coreGen, golden){
  val supportedInstrs = compiledCore.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)
  val gp = golden.gp


  def initFromBin(binFile: String, addr:Long) = {
    dCache.initFromBin(binFile, addr)
    golden.ctx.dCache.initFromBin(binFile, addr)
    iCache.initFromBin(binFile, addr, supportedInstrs)
    this
  }

  def reset()= {
    golden.reset()
    iCache.reset()
    dCache.reset()
    this

  }

  def run(timeout:Long) = {
    doSim(timeout)
  }
}

object VortexCoreBinTestBench extends App {
  val gp = GlobalParam()
  scribe.Logger.root.withMinimumLevel(Level.Trace).replace()
  val tb = new VortexCoreBinTestbench(new VortexCore(gp), new CoreSimulator[VortexSimContext](gp, new VortexSimContext(gp), (warpId, context) => new WarpSimulator[VortexSimContext](warpId, context)))
  tb.reset().initFromBin("/home/cxzzzz/Programming/compiler/rvcc/rvcc/firmware.bin", 0)
  tb.run(100000)
}
