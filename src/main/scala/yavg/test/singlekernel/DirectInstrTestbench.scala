package yavg.test.singlekernel

import org.scalacheck.Gen
import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._
import yavg.test.lib.InstrRandomizer

trait DirectInstrTestbench extends SingleInstrTestbench {

  val supportedInstrs: scala.collection.Seq[Instruction]
  val cp: YavgCoreParam
  override def run(timeout: Long) = ???

  def run(timeout:Long, instrs: Map[Long, Seq[Instruction]], default:Instruction) = {
    this.withInstrs(instrs, default)
    scribe.info(s"test seq: ${instrs}")
    doSim(timeout, name = "DirectInstrTestbench")
  }
}



