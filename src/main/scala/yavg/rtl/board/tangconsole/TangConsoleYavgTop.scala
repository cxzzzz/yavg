package yavg.rtl.board.tangconsole

import java.nio.file.{Files, Paths}

import spinal.core._
import spinal.core.fiber.Fiber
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
import yavg.rtl.board.gowin.{BmbToGowinDdr3Bridge, GowinDdr3, GowinDdr3Pins, GowinJtag, GowinPll}
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.rtl.soc.{
  BmbMemPortPlugin,
  JtagInstructionPlugin,
  JtagInstructionService,
  UartPlugin,
  UartService,
  YavgSoc
}

/** Tang Console 138K FPGA top-level wrapping YavgSoc with Gowin PLL, GW_JTAG, and 1 GiB DDR3. */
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
    val ddr = GowinDdr3Pins()
  }

  val u_pll = new GowinPll()
  u_pll.io.clkin := io.clk
  u_pll.io.init_clk := io.clk
  u_pll.io.enclk0 := False
  u_pll.io.enclk1 := True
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

  val u_ddr3 = new GowinDdr3()
  u_ddr3.io.clk := io.clk
  u_ddr3.io.memory_clk := u_pll.io.clkout2
  u_ddr3.io.pll_lock := u_pll.io.lock
  u_ddr3.io.rst_n := io.resetn
  u_ddr3.io.sr_req := False
  u_ddr3.io.ref_req := False
  u_ddr3.io.pins <> io.ddr
  // Gowin DDR3 pll_stop is active-low (1 = enable memory_clk, 0 = gate during calibration).
  u_pll.io.enclk2 := u_ddr3.io.pll_stop

  val ddrCd = ClockDomain(
    clock = u_ddr3.io.clk_out,
    reset = u_ddr3.io.ddr_rst,
    frequency = FixedFrequency(TangConsoleYavgTop.ddrClkFreq),
    config = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = HIGH)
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

  val ddrBridge = Fiber build {
    val ddrBus = soc.host[BmbMemPortPlugin].bus
    val bridge = new BmbToGowinDdr3Bridge(
      inputParam = ddrBus.p,
      ddrCfg = u_ddr3.appCfg,
      inputCd = yavgCd,
      ddrCd = ddrCd
    )
    bridge.io.input << ddrBus
    bridge.io.ddr <> u_ddr3.io.app
    bridge
  }

  // Active-low onboard LED: off during calibration, steady on once DDR3 init_calib_complete asserts.
  val statusLed = yavgCd on new Area {
    val calibDone = BufferCC(u_ddr3.io.app.calibDone, init = False)
    io.led := !calibDone
  }
}

object TangConsoleYavgTop {
  val clkFreq: HertzNumber = 80 MHz
  val ddrClkFreq: HertzNumber = 100 MHz

  def soc(coreGen: YavgCoreParam => YavgCore = YavgCore.default): YavgSoc = {
    val sp = YavgSocketParam(
      coreParam = YavgCoreParam(threadNumPerWarp = 8, warpNum = 8),
      sharedMemSize = 16 KiB,
      memDataWidth = 256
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

    val ddrMem = new BmbMemPortPlugin(size = 1 GiB, dataWidth = sp.memDataWidth)
    ddrMem.allocate("ROM", 16 MiB)
    ddrMem.allocate("LOCAL_MEM", 16 MiB)
    ddrMem.allocate("RAM", 512 MiB)

    YavgSoc
      .base(sp = sp, coreGen = coreGen)
      .addPlugins(
        Seq(
          ddrMem,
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
