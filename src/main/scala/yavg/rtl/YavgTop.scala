package yavg.rtl

import spinal.core._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared, Axi4SharedArbiter, Axi4SharedDecoder, Axi4SharedOnChipRam, Axi4SharedToApb3Bridge, Axi4SlaveFactory}
import spinal.lib.bus.misc.{BusSlaveFactoryAddressWrapper, SizeMapping}
import spinal.lib.com.jtag.Jtag
import spinal.lib._
import spinal.lib.system.debugger.{JtagAxi4SharedDebugger, SystemDebugger, SystemDebuggerConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import spinal.lib.com.uart.{Apb3UartCtrl, Uart, UartCtrl, UartCtrlConfig, UartCtrlGenerics, UartCtrlInitConfig, UartCtrlMemoryMappedConfig, UartParityType}

import scala.collection.mutable
import scala.language.postfixOps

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
  axiDecoder.rework {
    assert(axiDecoder.pendingError === False, "axi decoder error")
  }

  sysDbg.io.axi <> axiDecoder.io.input

  val sysAxi = axiDecoder.io.sharedOutputs(0).toAxi4()
  val defaultAxiShared = axiDecoder.io.sharedOutputs(1)
  defaultAxiShared <> io.axi

  // baseDcrs
  val axiSlaveFactory = new Axi4SlaveFactory(sysAxi.toFullConfig())
  io.baseDcrs.valid.setAsReg() init False
  axiSlaveFactory.write(io.baseDcrs.valid, address = sysCtrlMap.base + 0)
  when(io.baseDcrs.fire){
    io.baseDcrs.valid := False
  }
  axiSlaveFactory.read(io.baseDcrs.ready, address = sysCtrlMap.base + 0)

  io.baseDcrs.payload.setAsReg()
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupPC, address = sysCtrlMap.base + 4)
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupArg, address = sysCtrlMap.base + 4 + (io.baseDcrs.startupPC.getWidth / 8))
}

class Axi4SharedUartCtrl(config : UartCtrlMemoryMappedConfig, axiConfig:Axi4Config, sizeMapping: SizeMapping ) extends Component {
  val io = new Bundle {
    val axi = slave(Axi4Shared(axiConfig.copy(useLen = true)))
    val uart = master(Uart(ctsGen = config.uartCtrlConfig.ctsGen, rtsGen = config.uartCtrlConfig.rtsGen))
    val interrupt = out Bool()
  }

  val uartCtrl = new UartCtrl(config.uartCtrlConfig)
  io.uart <> uartCtrl.io.uart

  val busCtrl =  new BusSlaveFactoryAddressWrapper(Axi4SlaveFactory(io.axi.toAxi4()), sizeMapping.base)
  //val busCtrl =  Axi4SlaveFactory(io.axi.toAxi4())
  val bridge = uartCtrl.driveFrom(busCtrl, config)
  io.interrupt := bridge.interruptCtrl.interrupt
}

class YavgTop(val tp: YavgTopParam, coreGen: (YavgCoreParam)=> YavgCore) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam

  clockDomain.frequency = FixedFrequency(tp.defaultFreq)

  val uartCtrlMemoryMappedConfig = UartCtrlMemoryMappedConfig(
    uartCtrlConfig = new UartCtrlGenerics(),
    initConfig = UartCtrlInitConfig(baudrate = 115200,
      dataLength = 7, parity = UartParityType.EVEN
    )
  )

  val memDataWidth = cp.xlen


  val io = new Bundle {
    val jtag = slave(Jtag())
    val uart = master(Uart(ctsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.ctsGen, rtsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.rtsGen))
  }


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

  val uart = new Axi4SharedUartCtrl(config = uartCtrlMemoryMappedConfig,
    axiConfig = axiArbiter.outputConfig, sizeMapping = tp.uartMap
  )
  uart.io.uart <> io.uart

  val memMaps = mutable.LinkedHashMap(
    tp.romMemMap -> rom.io.axi,
    tp.globalMemMap -> globalMem.io.axi,
    tp.localMemMap -> localMem.io.axi,
    tp.uartMap -> uart.io.axi,
  )

  val axiDecoder = new Axi4SharedDecoder(axiArbiter.outputConfig, readDecodings = Seq(), writeDecodings = Seq(),sharedDecodings =
    memMaps.keys.toSeq
  )
  axiDecoder.rework {
    assert(axiDecoder.pendingError === False, "axi decoder error")
  }

  axiArbiter.io.output >> axiDecoder.io.input
  for((memBus, i) <- memMaps.values.zipWithIndex) axiDecoder.io.sharedOutputs(i) >> memBus
}

object YavgTopMain extends App {
  val tp = YavgTopParam()
  SpinalVerilog(new YavgTop(tp, (cp) => YavgCore.default(cp)))
}

