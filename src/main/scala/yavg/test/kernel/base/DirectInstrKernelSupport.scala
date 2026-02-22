package yavg.test.kernel.base

import yavg.YavgCoreParam
import yavg.isa.Instruction

trait DirectInstrKernelSupport extends SingleInstrKernelSupport {

  val supportedInstrs: scala.collection.Seq[Instruction]
  val cp: YavgCoreParam
  override def run(timeout: Long) = ???

  def run(timeout:Long, instrs: Map[Long, Seq[Instruction]], default:Instruction) = {
    this.withInstrs(instrs, default)
    scribe.info(s"test seq: ${instrs}")
    println(s"test seq: ${instrs.head._2.zipWithIndex.map{case (k, v) => s"$v*4: $k"}}")
    doSim(timeout, name = "DirectInstrTestbench")
  }

  override def run(timeout: Long, instrs: collection.Seq[Instruction]): Unit = ???
}



