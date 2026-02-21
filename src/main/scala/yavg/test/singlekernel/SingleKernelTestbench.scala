package yavg.test.singlekernel

import yavg.isa.Instruction

trait SingleKernelTestbench {
  protected var startupPC = 0L
  def withStartupPC(pc:Long):this.type = {
    this.startupPC = pc
    this
  }

  protected var defaultInstr: Option[Instruction] = None
  protected var instrs: Map[Long, Seq[Instruction]] = Map()
  def withInstrs(instrs:Map[Long,Seq[Instruction]], default: Instruction = null) = {
    this.instrs = instrs
    this.defaultInstr = Option(default)
    this
  }

  protected var initData: Map[Long, Array[Byte]] = Map()
  def withInitData(data: Map[Long, Array[Byte]]) = {
    this.initData = data
    this
  }

  def doSim(timeout: Long = 0, name: String = "test"): Unit

  def run(timeout: Long = 0): Unit
}
