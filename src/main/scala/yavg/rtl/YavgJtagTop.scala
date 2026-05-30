package yavg.rtl

import spinal.core._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared, Axi4SharedDecoder, Axi4SlaveFactory}
import spinal.lib.bus.misc.{BusSlaveFactoryAddressWrapper, SizeMapping}
import spinal.lib.com.jtag.Jtag
import spinal.lib.com.uart.{Uart, UartCtrl, UartCtrlGenerics, UartCtrlInitConfig, UartCtrlMemoryMappedConfig, UartParityType}
import spinal.lib._
import spinal.lib.system.debugger.{JtagAxi4SharedDebugger, SystemDebuggerConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgTopParam}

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
  val bridge = uartCtrl.driveFrom(busCtrl, config)
  io.interrupt := bridge.interruptCtrl.interrupt
}

class YavgJtagTop(val tp: YavgTopParam, coreGen: (YavgCoreParam)=> YavgCore) extends Component {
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

  val soc = new YavgSoc(tp, coreGen,
    loaderAxiConfig = sysCtrl.axiConfig,
    uartCtrlMemoryMappedConfig = uartCtrlMemoryMappedConfig
  )
  soc.io.loaderAxi << sysCtrl.io.axi
  soc.io.baseDcrs << sysCtrl.io.baseDcrs
  soc.io.uart <> io.uart

  def socket: YavgSocket = soc.socket
}
