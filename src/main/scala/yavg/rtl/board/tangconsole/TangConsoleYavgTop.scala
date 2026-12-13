package yavg.rtl.board.tangconsole

import spinal.core._
import spinal.lib.bus.amba4.axi.Axi4Config
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.com.uart.{UartCtrlGenerics, UartCtrlInitConfig, UartCtrlMemoryMappedConfig, UartParityType, UartStopType}
import spinal.lib._
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.rtl.YavgSoc
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}

class TangConsoleYavgTop(val tp: YavgTopParam, coreGen: YavgCoreParam => YavgCore) extends Component {
  noIoPrefix()

  val sp = tp.socketParam
  val cp = sp.coreParam

  clockDomain.frequency = FixedFrequency(tp.defaultFreq)

  val uartCtrlConfig = UartCtrlGenerics()
  val uartInitConfig = UartCtrlInitConfig(
    baudrate = 115200,
    dataLength = 7,
    parity = UartParityType.NONE,
    stop = UartStopType.ONE
  )
  val uartCtrlMemoryMappedConfig = UartCtrlMemoryMappedConfig(
    uartCtrlConfig = uartCtrlConfig,
    initConfig = uartInitConfig,
    busCanWriteClockDividerConfig = false,
    busCanWriteFrameConfig = false,
    txFifoDepth = 32,
    rxFifoDepth = 32
  )

  val loaderAxiConfig = Axi4Config(
    addressWidth = cp.addrWidth,
    dataWidth = cp.xlen,
    idWidth = 1,
    useId = true,
    useRegion = false,
    useBurst = false,
    useLock = false,
    useCache = false,
    useSize = true,
    useQos = false,
    useLen = false,
    useLast = true,
    useResp = true,
    useProt = true,
    useStrb = true
  )

  val io = new Bundle {
    val rxp = in Bool()
    val txp = out Bool()
    val done_led = out Bool()
    val ready_led = out Bool()
    val sys_act = out Bool()
  }

  val soc = new YavgSoc(tp, coreGen,
    loaderAxiConfig = loaderAxiConfig,
    uartCtrlMemoryMappedConfig = uartCtrlMemoryMappedConfig
  )
  val loader = new UartLoader(cp, loaderAxiConfig, uartInitConfig)

  soc.io.loaderAxi << loader.io.axi
  soc.io.baseDcrs << loader.io.baseDcrs

  loader.io.uart.rxd := io.rxp
  soc.io.uart.rxd := io.rxp
  io.txp := Mux(loader.io.active, loader.io.uart.txd, soc.io.uart.txd)

  io.ready_led := loader.io.active
  io.done_led := !loader.io.active
  io.sys_act := RegNext(!loader.io.active) init False
}

object TangConsoleYavgTopMain extends App {
  val cp = YavgCoreParam(threadNumPerWarp = 4, warpNum = 4)
  val tp = YavgTopParam(
    socketParam = YavgSocketParam(
      coreParam = cp,
      sharedMemMap = SizeMapping(0x8000_0000L, 16 KiB)
    ),
    globalMemMap = SizeMapping(0x9000_0000L, 64 KiB),
    localMemMap = SizeMapping(0x8800_0000L, 64 KiB),
    romMemMap = SizeMapping(0x0000_0000L, 32 KiB),
    defaultFreq = 10 MHz
  )

  SpinalConfig(
    defaultClockDomainFrequency = FixedFrequency(tp.defaultFreq),
    defaultConfigForClockDomains = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW),
    targetDirectory = "build/tang_console_138k/rtl"
  ).withPluginHierarchy()
    .addStandardMemBlackboxing(blackboxByteEnables)
    .generateVerilog(new TangConsoleYavgTop(tp, YavgCore.default))
}
