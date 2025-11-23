package yavg.test.core

import scribe.{Level, Logger}
import scribe.file._
import yavg.GlobalParam
import yavg.isa.Vortex._
import yavg.isa.{Instruction, VortexCoreContext}
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator}
import scopt.OParser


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
  case class Config(
                    binFile: String = "",
                    addr: Long = 0,
                    timeout: Long = 1_000_000_000,
                    logLevel: Level = Level.Info
                   )
  val builder = OParser.builder[Config]
  val parser = {
    import builder._
    OParser.sequence(
      programName("VortexCoreBinTestBench"),
      arg[String]("<binFile>")
        .required()
        .action((x, c) => c.copy(binFile = x))
        .text("bin file"),
      opt[Long]('a', "addr")
        .action((x, c) => c.copy(addr = x))
        .text("address"),
      opt[Long]('t', "timeout")
        .action((x, c) => c.copy(timeout = x))
        .text("timeout"),
      opt[Level]('l',"log-level")(scopt.Read.reads(Level(_)))
        .action((x, c) => c.copy(logLevel = x))
        .text("log level, default is Info")
    )
  }

  OParser.parse(parser, args, Config()) match {
    case Some(config) =>
      val gp = GlobalParam()
      scribe.Logger.root.withMinimumLevel(config.logLevel).withHandler(writer=new FileWriter("log.txt")).replace()
      val tb = new CoreBinTestbench(new VortexCore(gp), new CoreSimulator(new VortexCoreContext(gp)))
      tb.withBinFile(config.binFile, config.addr)
      tb.run(config.timeout)
    case _ =>
      System.exit(1)
  }
}