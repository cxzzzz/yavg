package yavg.rtl.board.tangconsole

import java.nio.file.{Files, Paths}

import spinal.core._
import spinal.lib._
import spinal.lib.com.jtag.Jtag
import spinal.lib.com.uart.{
  UartCtrlGenerics,
  UartCtrlInitConfig,
  UartCtrlMemoryMappedConfig,
  UartParityType,
  UartStopType
}
import spinal.lib.system.debugger.SystemDebuggerConfig
import yavg.{YavgCoreParam, YavgSocketParam}
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.rtl.soc.{
  JtagPlugin,
  JtagService,
  OnChipRamPlugin,
  UartPlugin,
  UartService,
  YavgSoc,
  YavgSocketService
}

class TangConsoleYavgTop(coreGen: YavgCoreParam => YavgCore = YavgCore.default) extends Component {
  noIoPrefix()

  val soc = TangConsoleYavgTop.soc(coreGen)

  val io = new Bundle {
    val jtag = slave(Jtag())
    val rxp = in Bool ()
    val txp = out Bool ()
  }

  soc.host[JtagService].jtagIo <> io.jtag
  val uart = soc.host[UartService].uartIo
  uart.rxd := io.rxp
  io.txp := uart.txd
}

object TangConsoleYavgTop {
  val clkFreq: HertzNumber = 10 MHz

  def soc(coreGen: YavgCoreParam => YavgCore = YavgCore.default): YavgSoc = {
    val sp = YavgSocketParam(
      coreParam = YavgCoreParam(threadNumPerWarp = 4, warpNum = 8),
      sharedMemSize = 16 KiB
    )
    val s = YavgSoc.base(sp = sp, coreGen = coreGen)

    val rom = new OnChipRamPlugin(32 KiB, dataWidth = sp.memDataWidth, addrPriority = 1)
    rom.allocate("ROM")

    val localRam = new OnChipRamPlugin(64 KiB, dataWidth = sp.memDataWidth)
    s[YavgSocketService].setLocalMemMap(localRam.allocate("LOCAL_MEM"))

    val mainRam = new OnChipRamPlugin(64 KiB, dataWidth = sp.memDataWidth)
    mainRam.allocate("RAM")

    val uartCfg = UartCtrlMemoryMappedConfig(
      uartCtrlConfig = UartCtrlGenerics(),
      initConfig = UartCtrlInitConfig(
        baudrate = 115200,
        dataLength = 7,
        parity = UartParityType.NONE,
        stop = UartStopType.ONE
      ),
      busCanWriteClockDividerConfig = false,
      busCanWriteFrameConfig = false,
      txFifoDepth = 32,
      rxFifoDepth = 32
    )

    s.addPlugins(
      Seq(
        rom,
        localRam,
        mainRam,
        new UartPlugin(uartCfg),
        new JtagPlugin(SystemDebuggerConfig(memAddressWidth = sp.coreParam.addrWidth))
      )
    )
  }
}

object TangConsoleYavgTopMain extends App {
  val workDir = Paths.get(args.headOption.getOrElse("build/tang_console_138k"))
  val rtlDir = workDir.resolve("rtl")
  Files.createDirectories(rtlDir)

  val report = SpinalConfig(
    defaultClockDomainFrequency = FixedFrequency(TangConsoleYavgTop.clkFreq),
    defaultConfigForClockDomains = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW),
    targetDirectory = rtlDir.toString
  ).withPluginHierarchy()
    .addStandardMemBlackboxing(blackboxByteEnables)
    .generateVerilog(new TangConsoleYavgTop(YavgCore.default))

  report.toplevel.soc.platformConfig.writeTo(workDir.resolve("platform"), "tang_console_138k")
}
