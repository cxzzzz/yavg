package yavg.test.kernel.base

trait BinKernelSupport extends KernelTestbench {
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
