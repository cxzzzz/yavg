package yavg.rtl

import spinal.core._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared, Axi4SharedArbiter, Axi4SharedDecoder, Axi4SharedOnChipRam, Axi4SlaveFactory}
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.com.jtag.Jtag
import spinal.lib._
import spinal.lib.system.debugger.{JtagAxi4SharedDebugger, SystemDebugger, SystemDebuggerConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}

import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver

import scala.collection.mutable

class YavgSysCtrl(sysDbgConfig: SystemDebuggerConfig,
                  sysCtrlMap: SizeMapping,
                  cp: YavgCoreParam
                 ) extends Component {
  val axiConfig = sysDbgConfig.getMemAxi4SharedConfig

  val io = new Bundle {
    val jtag = slave(Jtag())
    val axi = master(Axi4Shared(axiConfig))
    val baseDcrs = master(Stream(new BaseDcrs(cp.xlen)))
  }

  val sysDbg = new JtagAxi4SharedDebugger(sysDbgConfig)
  io.jtag <> sysDbg.io.jtag

  assert(sysCtrlMap.base + sysCtrlMap.size == (1L << axiConfig.addressWidth),
    s"sysCtrlMemMap must be located at the end of the address space"
  )
  val defaultMemMap = SizeMapping(0L, sysCtrlMap.base)
  val axiDecoder = new Axi4SharedDecoder(axiConfig, readDecodings = Seq(), writeDecodings = Seq(),
    sharedDecodings = Seq(
      sysCtrlMap,
      defaultMemMap
    )
  )
  sysDbg.io.axi <> axiDecoder.io.input

  val sysAxi = axiDecoder.io.sharedOutputs(0).toAxi4()
  val defaultAxiShared = axiDecoder.io.sharedOutputs(1)
  defaultAxiShared <> io.axi

  val axiSlaveFactory = new Axi4SlaveFactory(sysAxi.toFullConfig())

  io.baseDcrs.valid.setAsReg() init False
  axiSlaveFactory.write(io.baseDcrs.valid, address = 0)
  when(io.baseDcrs.fire){
    io.baseDcrs.valid := False
  }
  axiSlaveFactory.read(io.baseDcrs.ready, address = 0)

  io.baseDcrs.payload.setAsReg()
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupPC, address = 4)
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupArg, address = 4 + (io.baseDcrs.startupPC.getWidth / 8))
}

class YavgTop(tp: YavgTopParam, coreGen: (YavgCoreParam)=> YavgCore) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam

  val io = new Bundle {
    val jtag = slave(Jtag())
  }

  val memDataWidth = cp.xlen

  val sysCtrl = new YavgSysCtrl(new SystemDebuggerConfig(
      memAddressWidth = cp.addrWidth,
      memDataWidth = memDataWidth,
      remoteCmdWidth = 1),
      sysCtrlMap = tp.sysCtrlMap,
      cp = cp
  )

  sysCtrl.io.jtag <> io.jtag

  val socket = new YavgSocket(tp.socketParam, coreGen)
  socket.io.baseDcrs << sysCtrl.io.baseDcrs
  val socketMemBus = socket.io.mem.toAxi4Shared().pipelined(
    arw = StreamPipe.FULL,
    w = StreamPipe.FULL,
    b = StreamPipe.FULL,
    r = StreamPipe.FULL,
  )

  val axiArbiter = new Axi4SharedArbiter(
    socketMemBus.config.copy(idWidth = socketMemBus.config.idWidth + log2Up(2)),
    readInputsCount = 0, writeInputsCount = 0, sharedInputsCount = 2,
    routeBufferSize = 4
  )
  axiArbiter.io.sharedInputs(0) << sysCtrl.io.axi
  axiArbiter.io.sharedInputs(1) << socketMemBus

  val rom = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.romMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )
  val globalMem = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.globalMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )
  val localMem = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.localMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )
  val memMaps = mutable.LinkedHashMap(
    tp.romMemMap -> rom,
    tp.globalMemMap -> globalMem,
    tp.localMemMap -> localMem,
  )

  val axiDecoder = new Axi4SharedDecoder(axiArbiter.outputConfig, readDecodings = Seq(), writeDecodings = Seq(),sharedDecodings =
    memMaps.keys.toSeq
  )
  axiArbiter.io.output >> axiDecoder.io.input
  for((mem, i) <- memMaps.values.zipWithIndex) axiDecoder.io.sharedOutputs(i) >> mem.io.axi
}

object YavgTopMain extends App {
  val tp = YavgTopParam()
  SpinalVerilog(new YavgTop(tp, (cp) => YavgCore.default(cp)))
}

class SystemDebuggerDriver(jtagDriver: JtagDriver) {
  def boolsFrom(value: BigInt, width: Int): Seq[Boolean] =
    (0 until width).map(i => ((value >> i) & 1) == 1)

  def bitsToBigInt(bits: Seq[Boolean]): BigInt =
    bits.zipWithIndex.foldLeft(BigInt(0)) { case (acc, (b, i)) =>
      if (b) acc | (BigInt(1) << i) else acc
    }

  def reset(): Unit = {
    // 5 TMS=1 to enter Test-Logic-Reset
    jtagDriver.doTmsSeq(Seq.fill(5)(true))
    // 1 TMS=0 to enter Run-Test/Idle
    jtagDriver.doTmsSeq(Seq.fill(10)(false))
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
    gotoShiftIR()
    jtagDriver.doScanChain(boolsFrom(ir, width), flipTms = true)
    exitShift(flipTms = true)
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
    val sizeLog2 = sizeBytes match {
      case 1 => 0
      case 2 => 1
      case 4 => 2
      case _ => 2
    }

    val cmd = (addr << 8) |
      (data << 40) |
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

object YavgTopSim extends App {
  val tp = YavgTopParam()
  val cp = YavgCoreParam()
  val dut = SimConfig.withVcdWave.compile(new YavgTop(tp, (cp) => YavgCore.default(cp)))
  dut.doSim(seed = 1){ dut =>
    SimTimeout(500 us)
    dut.clockDomain.forkStimulus(5 ns)
    dut.clockDomain.waitFallingEdge()
    val jtagDriver = new JtagDriver(dut.io.jtag, (50 ns))
    val debugger = new SystemDebuggerDriver(jtagDriver)

    def testMem(addr: BigInt, data: BigInt, sizeBytes: Int = 4): Unit = {
      debugger.writeMem(addr, data, sizeBytes = sizeBytes)
      val dataOut = debugger.readMem(addr, sizeBytes = sizeBytes)
      assert(dataOut == data, s"readMem(0x${addr.toString(16)}) = 0x${dataOut.toString(16)} (expected 0x${data.toString(16)})")
    }

    debugger.reset()

    testMem(tp.globalMemMap.base, 0x12345678L, sizeBytes = 4)
    testMem(tp.globalMemMap.base + tp.globalMemMap.size - 4, 0x87654321L, sizeBytes = 4)

    testMem(tp.romMemMap.base, 0x12345678L, sizeBytes = 4)
    testMem(tp.romMemMap.base + tp.romMemMap.size - 4, 0x87654321L, sizeBytes = 4)

    testMem(tp.localMemMap.base, 0x12345678L, sizeBytes = 4)
    testMem(tp.localMemMap.base + tp.localMemMap.size - 4, 0x87654321L, sizeBytes = 4)

    simSuccess()
  }
}

