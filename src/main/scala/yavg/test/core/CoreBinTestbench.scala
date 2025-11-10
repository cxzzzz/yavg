package yavg.test.core

import scribe.{Level, Logger}
import scribe.file._
import yavg.GlobalParam
import yavg.isa.Vortex._
import yavg.isa.{Instruction, VortexCoreContext}
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}


class CoreBinTestbench(hw: =>VortexCore, sim: CoreSimulator) extends CoreTestbench(hw, sim){

  def withBinFile(binFile: String, addr:Long) = {

    val bin = new java.io.FileInputStream(binFile)
    val binData = new Array[Byte](bin.available())
    bin.read(binData)
    this.withInitData(Map(addr -> binData))

    val supportedInstrs = compiledHw.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions).toSeq
    val instrs = Instruction.decode(binData,supportedInstrs).map{
      case( offset, instr) => (addr + offset, Seq(instr))
    }
    this.withInstrs(instrs)
    this
  }

  def run(timeout:Long) = {
    doSim(timeout)
  }
}

object VortexCoreBinTestBench extends App {
  val gp = GlobalParam()
  //scribe.Logger.root.withMinimumLevel(Level.Trace).replace()
  scribe.Logger.root.withMinimumLevel(Level.Info).withHandler(writer=new FileWriter("log.txt")).replace()
  val tb = new CoreBinTestbench(new VortexCore(gp), new CoreSimulator(new VortexCoreContext(gp)))
  //tb.withBinFile("/home/cxzzzz/Programming/compiler/rvcc/rvcc/firmware.bin", 0)
  tb.withBinFile("/home/cxzzzz/Programming/compiler/yavg-runtime/build/output.bin", 0)
  tb.run(1_000_000_000)
}