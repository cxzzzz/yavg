package yavg.test.singlekernel

import yavg.isa.Instruction
import yavg.rtl.core.execute.ExecutePlugin

trait BinTestbench extends SingleKernelTestbench {
  def withBinFile(binFile: String, addr:Long) = {
    val bin = new java.io.FileInputStream(binFile)
    val binData = new Array[Byte](bin.available())
    bin.read(binData)
    this.withInitData(Map(addr -> binData))
    this
  }

  def run(timeout:Long) = {
    doSim(timeout)
  }

}
