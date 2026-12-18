package yavg.rtl

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbDecoder, BmbParameter, BmbSlaveFactory, BmbSourceParameter}
import spinal.lib.bus.misc.{DefaultMapping, SizeMapping}
import spinal.lib.com.jtag.Jtag
import spinal.lib.com.uart.{Uart, UartCtrlGenerics, UartCtrlInitConfig, UartCtrlMemoryMappedConfig, UartParityType}
import spinal.lib.system.debugger.{JtagBridge, SystemDebugger, SystemDebuggerConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgTopParam}

object JtagBmbDebugger {
  private case class Context() extends Bundle {
    val isWrite = Bool()
    val byteOff = UInt(2 bits)
  }

  def bmbParam(c: SystemDebuggerConfig): BmbParameter = {
    require(c.memDataWidth == 32, "JtagBmbDebugger only supports 32-bit data width")
    BmbAccessParameter(c.memAddressWidth, c.memDataWidth)
      .addSources(
        1,
        BmbSourceParameter(
          contextWidth = Context().getBitsWidth,
          lengthWidth = 2,
          maximumPendingTransaction = 1
        )
      )
      .toBmbParameter()
  }
}

/** JTAG SystemDebugger with native BMB master port; filters write acks and aligns sub-word reads via context. */
class JtagBmbDebugger(c: SystemDebuggerConfig) extends Component {
  val bmbParam: BmbParameter = JtagBmbDebugger.bmbParam(c)

  val io = new Bundle {
    val jtag = slave(Jtag())
    val bus = master(Bmb(bmbParam))
  }

  val jtagBridge = new JtagBridge(c)
  jtagBridge.io.jtag <> io.jtag

  val debugger = new SystemDebugger(c)
  debugger.io.remote <> jtagBridge.io.remote

  private val mem = debugger.io.mem
  private val wordIdx = UInt(c.memAddressWidth - 2 bits)
  private val byteOff = UInt(2 bits)
  (wordIdx, byteOff) := mem.cmd.address

  private val cmdCtx = JtagBmbDebugger.Context()
  cmdCtx.isWrite := mem.cmd.wr
  cmdCtx.byteOff := byteOff

  // Enforce maximumPendingTransaction = 1 and completion ordering across consecutive JTAG ops under stalls.
  private val pending = RegInit(False)
  pending.setWhen(io.bus.cmd.fire)
  pending.clearWhen(io.bus.rsp.fire)

  io.bus.cmd.arbitrationFrom(mem.cmd.haltWhen(pending))
  io.bus.cmd.source := 0
  when(mem.cmd.wr) {
    io.bus.cmd.setWrite()
  } otherwise {
    io.bus.cmd.setRead()
  }
  io.bus.cmd.address := wordIdx @@ U(0, 2 bits)
  io.bus.cmd.length := 3
  io.bus.cmd.data := mem.cmd.data
  io.bus.cmd.mask := mem.cmd.size.mux(
    U(0) -> B"0001",
    U(1) -> B"0011",
    default -> B"1111"
  ) |<< byteOff
  io.bus.cmd.context := cmdCtx.asBits
  io.bus.cmd.last := True

  private val rspCtx = io.bus.rsp.context.as(JtagBmbDebugger.Context())
  // SystemDebuggerDriver does not consume remote.rsp on writes, so swallow BMB write acks.
  mem.rsp.valid := io.bus.rsp.valid && !rspCtx.isWrite
  mem.rsp.payload := io.bus.rsp.data >> (rspCtx.byteOff @@ U(0, 3 bits))
  io.bus.rsp.ready := True

  when(io.bus.rsp.fire) {
    assert(io.bus.rsp.isSuccess, "JtagBmbDebugger BMB decode/access error")
  }
}

class YavgSysCtrl(
    sysDbgConfig: SystemDebuggerConfig,
    sysCtrlMap: SizeMapping,
    cp: YavgCoreParam
) extends Component {
  val bmbParam: BmbParameter = JtagBmbDebugger.bmbParam(sysDbgConfig)

  val io = new Bundle {
    val jtag = slave(Jtag())
    val bus = master(Bmb(bmbParam))
    val baseDcrs = master(Stream(new BaseDcrs(cp.xlen)))
  }

  val sysDbg = new JtagBmbDebugger(sysDbgConfig)
  io.jtag <> sysDbg.io.jtag

  val bmbDecoder = BmbDecoder(
    p = bmbParam,
    mappings = Seq(sysCtrlMap, DefaultMapping),
    capabilities = Seq(bmbParam, bmbParam)
  )
  sysDbg.io.bus >> bmbDecoder.io.input
  bmbDecoder.io.outputs(1) >> io.bus

  val busCtrl = BmbSlaveFactory(bmbDecoder.io.outputs(0))
  io.baseDcrs.valid.setAsReg() init False
  busCtrl.write(io.baseDcrs.valid, address = sysCtrlMap.base + 0)
  when(io.baseDcrs.fire) {
    io.baseDcrs.valid := False
  }
  busCtrl.read(io.baseDcrs.ready, address = sysCtrlMap.base + 0)

  io.baseDcrs.payload.setAsReg()
  busCtrl.readAndWriteMultiWord(io.baseDcrs.payload.startupPC, address = sysCtrlMap.base + 4)
  busCtrl.readAndWriteMultiWord(
    io.baseDcrs.payload.startupArg,
    address = sysCtrlMap.base + 4 + (io.baseDcrs.startupPC.getWidth / 8)
  )
}

class YavgJtagTop(val tp: YavgTopParam, coreGen: YavgCoreParam => YavgCore) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam

  clockDomain.frequency = FixedFrequency(tp.defaultFreq)

  val uartCtrlMemoryMappedConfig = UartCtrlMemoryMappedConfig(
    uartCtrlConfig = new UartCtrlGenerics(),
    initConfig = UartCtrlInitConfig(
      baudrate = 115200,
      dataLength = 7,
      parity = UartParityType.EVEN
    )
  )

  val memDataWidth = cp.xlen

  val io = new Bundle {
    val jtag = slave(Jtag())
    val uart = master(
      Uart(
        ctsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.ctsGen,
        rtsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.rtsGen
      )
    )
  }

  val sysCtrl = new YavgSysCtrl(
    new SystemDebuggerConfig(
      memAddressWidth = cp.addrWidth,
      memDataWidth = memDataWidth,
      remoteCmdWidth = 1
    ),
    sysCtrlMap = tp.sysCtrlMap,
    cp = cp
  )
  sysCtrl.io.jtag <> io.jtag

  val soc = new YavgSoc(
    tp,
    coreGen,
    loaderBmbParam = sysCtrl.bmbParam,
    uartCtrlMemoryMappedConfig = uartCtrlMemoryMappedConfig
  )
  soc.io.loaderBmb << sysCtrl.io.bus
  soc.io.baseDcrs << sysCtrl.io.baseDcrs
  soc.io.uart <> io.uart

  def socket: YavgSocket = soc.socket
}
