package yavg.test.runner

import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver

class SystemDebuggerDriver(jtagDriver: JtagDriver) {
  private var currentIr: Option[Int] = None

  def boolsFrom(value: BigInt, width: Int): Seq[Boolean] =
    (0 until width).map(i => ((value >> i) & 1) == 1)

  def bitsToBigInt(bits: Seq[Boolean]): BigInt =
    bits.zipWithIndex.foldLeft(BigInt(0)) { case (acc, (b, i)) =>
      if (b) acc | (BigInt(1) << i) else acc
    }

  def reset(flushReadAddr: Option[BigInt] = None): Unit = {
    currentIr = None
    // Drive TCK low first so the initial doTmsSeq step produces a real rising edge
    // (JtagDriver.doClockCycles asserts tck=true before tck=false).
    jtagDriver.jtag.tck #= false
    jtagDriver.jtag.tms #= true
    jtagDriver.jtag.tdi #= false
    sleep(jtagDriver.clockPeriod / 2)
    // >=6 TMS=1 rising edges guarantee Test-Logic-Reset from any random boot state
    jtagDriver.doTmsSeq(Seq.fill(6)(true))
    // Enter Run-Test/Idle
    jtagDriver.doTmsSeq(Seq.fill(10)(false))

    // Flush any boot transient in FlowCCUnsafeByToggle / StreamFragmentBitsDispatcher:
    // header 0xff matches no SystemDebugger port (even if a 1-bit CDC glitch shifted counter=1),
    // resynchronizing counter/headerLoaded/dataLoaded on `last=1` without issuing any BMB access.
    sendCmd(0xff)
    flushReadAddr.foreach(addr => readMem(addr, sizeBytes = 4))
  }

  def gotoShiftIR(): Unit = {
    jtagDriver.doTmsSeq(Seq(true, true, false, false))
  }

  def gotoShiftDR(): Unit =
    jtagDriver.doTmsSeq(Seq(true, false, false))

  def exitShift(flipTms: Boolean): Unit =
    jtagDriver.doTmsSeq(
      if (flipTms) Seq(true, false)
      else Seq(true, true, false))

  def shiftIR(ir: Int, width: Int): Unit = {
    if (currentIr.contains(ir)) return
    gotoShiftIR()
    jtagDriver.doScanChain(boolsFrom(ir, width), flipTms = true)
    exitShift(flipTms = true)
    currentIr = Some(ir)
  }

  def shiftDR(value: BigInt, width: Int): BigInt = {
    gotoShiftDR()
    val tdo = jtagDriver.doScanChain(boolsFrom(value, width), flipTms = true)
    exitShift(flipTms = true)
    bitsToBigInt(tdo)
  }

  /*
   * SystemDebugger mapping:
   * - IR=2: write remote.cmd bitstream
   * - IR=3: read remote.rsp (valid/error/data)
   * - DR cmd format (75b):
   *   bit[7:0]   = header (0 => mem.cmd)
   *   bit[39:8]  = address (32b)
   *   bit[71:40] = data (32b)
   *   bit[72]    = wr (1=write,0=read)
   *   bit[74:73] = size (log2(byte count))
   * - DR rsp format (34b):
   *   bit[0]     = valid
   *   bit[1]     = error
   *   bit[33:2]  = data
   */
  case class JtagMemRsp(valid: Boolean, error: Boolean, data: BigInt)

  private def sendCmd(cmd: BigInt): Unit = {
    shiftIR(ir = 2, width = 4)
    shiftDR(cmd, 75)
  }

  private def readRsp(): JtagMemRsp = {
    shiftIR(ir = 3, width = 4)
    val rspBits = shiftDR(0, 34)

    val valid = (rspBits & 1) == 1
    val error = ((rspBits >> 1) & 1) == 1
    val dataOut = rspBits >> 2

    JtagMemRsp(valid, error, dataOut)
  }

  def memAccess(
                  addr: BigInt,
                  data: BigInt = 0,
                  sizeBytes: Int = 4,
                 write: Boolean = false,
                 retryLimit: Int = 100
                ): JtagMemRsp = {
    require(sizeBytes == 1 || sizeBytes == 2 || sizeBytes == 4, s"Unsupported access size: $sizeBytes")
    require((addr & 0x3) + sizeBytes <= 4, s"Access crosses 32-bit word boundary: addr=0x${addr.toString(16)}, size=$sizeBytes")

    val sizeLog2 = sizeBytes match {
      case 1 => 0
      case 2 => 1
      case 4 => 2
    }
    val alignedData = if (write) data << ((addr & 0x3).toInt * 8) else data

    val cmd = (addr << 8) |
      (alignedData << 40) |
      (BigInt(if (write) 1 else 0) << 72) |
      (BigInt(sizeLog2) << 73)

    sendCmd(cmd)

    if(!write) {
      var rsp = readRsp()
      var attempts = 0
      while (!rsp.valid && attempts < retryLimit) {
        rsp = readRsp()
        attempts += 1
      }
      rsp
    } else {
      null
    }
  }

  def readMem(addr: BigInt, sizeBytes: Int = 4): BigInt = {
    val rsp = memAccess(addr, data = 0, sizeBytes = sizeBytes, write = false)
    require(rsp.valid, "JTAG rsp not ready (timeout)")
    require(!rsp.error, "JTAG rsp error")
    rsp.data
  }

  def writeMem(addr: BigInt, data: BigInt, sizeBytes: Int = 4): Unit = {
    memAccess(addr, data = data, sizeBytes = sizeBytes, write = true)
  }
}
