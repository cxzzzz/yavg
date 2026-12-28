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
import yavg.rtl.board.gowin.{GowinJtag, GowinPll}
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.rtl.soc.{
  JtagInstructionPlugin,
  JtagInstructionService,
  OnChipRamPlugin,
  UartPlugin,
  UartService,
  YavgSoc
}

/** Tang Console 138K FPGA top-level wrapping YavgSoc with Gowin PLL and GW_JTAG. */
class TangConsoleYavgTop(coreGen: YavgCoreParam => YavgCore = YavgCore.default) extends Component {
  noIoPrefix()

  val io = new Bundle {
    val clk = in Bool ()
    val resetn = in Bool ()
    val rxp = in Bool ()
    val txp = out Bool ()
    val led = out Bool ()
    // Connected to GW_JTAG hard pins; leave unconstrained in `.cst`.
    val jtag = slave(Jtag())
  }

  val u_pll = new GowinPll()
  u_pll.io.clkin := io.clk
  u_pll.io.init_clk := io.clk
  u_pll.io.enclk0 := False
  u_pll.io.enclk1 := True
  u_pll.io.enclk2 := False
  u_pll.io.reset := !io.resetn

  val yavgClk = u_pll.io.clkout1
  val yavgResetn = ResetCtrl.asyncAssertSyncDeassert(
    input = io.resetn && u_pll.io.lock,
    clockDomain = ClockDomain(yavgClk),
    inputPolarity = LOW,
    outputPolarity = LOW
  )
  val yavgCd = ClockDomain(
    clock = yavgClk,
    reset = yavgResetn,
    frequency = FixedFrequency(TangConsoleYavgTop.clkFreq),
    config = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = LOW)
  )

  val u_jtag = new GowinJtag()
  u_jtag.io.pads <> io.jtag
  val (jtagTck, jtagCtrl) = u_jtag.toJtagTapInstructionCtrl(chain = 1)

  val soc = yavgCd on TangConsoleYavgTop.soc(coreGen)

  val jtagSvc = soc.host[JtagInstructionService]
  jtagSvc.jtagTckIo := jtagTck
  jtagSvc.jtagCtrlIo <> jtagCtrl

  val uart = soc.host[UartService].uartIo
  uart.rxd := io.rxp
  io.txp := uart.txd

  val heartbeat = yavgCd on new Area {
    val cnt = Reg(UInt(25 bits)) init 0
    cnt := cnt + 1
    io.led := cnt.msb
  }
}

object TangConsoleYavgTop {
  val clkFreq: HertzNumber = 50 MHz

  def soc(coreGen: YavgCoreParam => YavgCore = YavgCore.default): YavgSoc = {
    val sp = YavgSocketParam(
      coreParam = YavgCoreParam(threadNumPerWarp = 4, warpNum = 8),
      sharedMemSize = 16 KiB
    )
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

    YavgSoc
      .base(sp = sp, coreGen = coreGen)
      .addPlugins(
        Seq(
          new OnChipRamPlugin("ROM", 32 KiB, dataWidth = sp.memDataWidth, addrPriority = 1),
          new OnChipRamPlugin("LOCAL_MEM", 64 KiB, dataWidth = sp.memDataWidth),
          new OnChipRamPlugin("RAM", 64 KiB, dataWidth = sp.memDataWidth),
          new UartPlugin(uartCfg),
          new JtagInstructionPlugin(
            dbgConfig = SystemDebuggerConfig(memAddressWidth = sp.coreParam.addrWidth)
          )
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
    noRandBoot = true,
    targetDirectory = rtlDir.toString
  ).withPluginHierarchy()
    .addStandardMemBlackboxing(blackboxByteEnables)
    .generateVerilog(new TangConsoleYavgTop(YavgCore.default))

  report.toplevel.soc.platformConfig.writeTo(workDir.resolve("platform"), "tang_console_138k")
}
