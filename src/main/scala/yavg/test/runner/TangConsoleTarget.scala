package yavg.test.runner

import scala.language.postfixOps

import scribe.AnyLogging
import spinal.core._
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.lib._
import spinal.lib.com.jtag.Jtag
import spinal.lib.com.jtag.sim.JtagDriver
import spinal.lib.com.uart.{UartParityType, UartStopType}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.core.RegFilePlugin
import yavg.emu.ctx.mem.{MemPlugin, MmioModel}
import yavg.rtl.board.gowin.{BmbToGowinDdr3Bridge, GowinDdr3App, GowinDdr3AppConfig}
import yavg.rtl.board.tangconsole.TangConsoleYavgTop
import yavg.rtl.core.YavgCore
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.soc.{
  BmbMemPortPlugin,
  JtagPlugin,
  JtagService,
  SocCtrlService,
  SocPlatformConfig,
  SystemDebuggerPlugin,
  SystemDebuggerService,
  UartService,
  YavgSocketService
}
import yavg.test.cases.Program

/** Vendor-neutral simulation wrapper for Tang Console 138K (`YavgSoc` + real `BmbToGowinDdr3Bridge`).
  *
  * Shares the exact [[TangConsoleYavgTop.soc]] configuration (8 threads/warp, 8 warps, 16 KiB shared
  * memory, 1 GiB DDR3 map, 115200 UART @ 80 MHz) and bridges external memory across 80 <-> 100 MHz
  * through [[BmbToGowinDdr3Bridge]] onto [[GowinDdr3App]] for [[GowinDdr3SimModel]].
  */
class TangConsoleSimTop(
    coreGen: yavg.YavgCoreParam => YavgCore = YavgCore.default,
    val ddrCfg: GowinDdr3AppConfig = GowinDdr3AppConfig(addrWidth = 29, dataWidth = 256)
) extends Component {
  val ddrCd = ClockDomain.external(
    "ddr",
    frequency = FixedFrequency(TangConsoleYavgTop.ddrClkFreq),
    config = ClockDomainConfig(resetKind = ASYNC, resetActiveLevel = HIGH)
  )

  val soc = TangConsoleYavgTop.soc(coreGen = coreGen)
  soc.replacePlugin[SystemDebuggerPlugin](
    new JtagPlugin(soc.host[SystemDebuggerPlugin].dbgConfig)
  )

  val io = new Bundle {
    val jtag = slave(Jtag())
    val rxp = in Bool ()
    val txp = out Bool ()
    val ddr = master(GowinDdr3App(ddrCfg))
  }

  val wiring = Fiber build {
    io.jtag <> soc.host[JtagService].jtagIo
    val uart = soc.host[UartService].uartIo
    uart.rxd := io.rxp
    io.txp := uart.txd

    val ddrBus = soc.host[BmbMemPortPlugin].bus
    val bridge = new BmbToGowinDdr3Bridge(
      inputParam = ddrBus.p,
      ddrCfg = ddrCfg,
      inputCd = this.clockDomain,
      ddrCd = ddrCd
    )
    bridge.io.input << ddrBus
    bridge.io.ddr <> io.ddr
  }
}

/** Simulation target for [[TangConsoleSimTop]] backed by the board-calibrated [[GowinDdr3SimModel]]. */
case class TangConsoleTarget(
    loadMode: SocTarget.LoadMode = SocTarget.LoadMode.Backdoor,
    ddrSimConfig: GowinDdr3SimConfig = GowinDdr3SimConfig()
) extends AnyLogging with SimTarget[TangConsoleSimTop] {

  override def coresOf(dut: TangConsoleSimTop): Seq[YavgCore] =
    dut.soc.host.list[YavgSocketService].flatMap(_.cores).toSeq

  override def clockPeriod: Long = hzToLong(TangConsoleYavgTop.clkFreq)
  override def clockFrequency: Option[HertzNumber] = Some(TangConsoleYavgTop.clkFreq)
  override def platformConfigOf(dut: TangConsoleSimTop): SocPlatformConfig = dut.soc.platformConfig
  override def mmioModelsOf(dut: TangConsoleSimTop): Seq[MmioModel] = dut.soc.mmioModels

  override def patchDut(dut: TangConsoleSimTop): Unit = {
    SocSimLoader.patch(dut.soc)
    dut.soc.host[SystemDebuggerService].debugger.dispatcher.headerShifter.simPublic()
  }

  private var lastDdrMem: Option[MemPlugin] = None
  private var checkRegions: Seq[spinal.lib.bus.misc.SizeMapping] = Nil

  /** Post-halt checker verifying `a0` return code and bit-exact global RAM/ROM contents against
    * the golden [[CoreEmulator]].
    *
    * Used by full-kernel runs where real 115200-baud UART TX flow-control polling (`rxp = true`)
    * intentionally executes extra status-poll loops not present in the cycle-unaware emulator.
    * `LOCAL_MEM` is excluded because `YavgSocket` lane-interleaves physical `LOCAL_MEM` addresses
    * in hardware while `CoreEmulator` uses linear per-thread addresses.
    */
  def resultChecker: SimChecker = new SimChecker {
    override def start(
        emu: CoreEmulator,
        cores: Seq[YavgCore],
        onFailure: String => Unit
    ): () => Unit = () => {
      require(cores.size == 1, s"resultChecker expects 1 core, got ${cores.size}")
      val hwA0 = cores.head.host[RegfileService].readRegfileSim(0, 0, 10)
      val swA0 = emu.ctx.host[RegFilePlugin].read(0)(0)(10)
      if (hwA0 != swA0) {
        onFailure(s"main() return register a0 mismatch: hw=$hwA0, emu=$swA0")
      }

      lastDdrMem match {
        case Some(hwMem) if checkRegions.nonEmpty =>
          val emuMem = emu.ctx.host[MemPlugin]
          val allAddrs = (emuMem.mem.keysIterator ++ hwMem.mem.keysIterator)
            .filter(addr => checkRegions.exists(_.hit(BigInt(addr))))
            .toSet
          var mismatches = 0
          var firstMsg = ""
          for (addr <- allAddrs) {
            val hwByte = hwMem.mem.getOrElse(addr, 0) & 0xff
            val swByte = emuMem.mem.getOrElse(addr, 0) & 0xff
            if (hwByte != swByte) {
              if (mismatches == 0) {
                firstMsg = f"DDR3 RAM/ROM mismatch at 0x$addr%08x: hw=0x$hwByte%02x, emu=0x$swByte%02x"
              }
              mismatches += 1
            }
          }
          if (mismatches > 0) {
            onFailure(s"$firstMsg (total $mismatches mismatched bytes)")
          } else {
            logger.info(s"DDR3 RAM/ROM + return-code check passed (${allAddrs.size} bytes verified, a0=$hwA0)")
          }
        case _ =>
          onFailure("DDR3 backing memory or RAM/ROM regions were not initialized")
      }
    }
  }

  override def open(dut: TangConsoleSimTop): TargetHandle = new TargetHandle {
    private val dbgSvc = dut.soc.host[SystemDebuggerService]
    private val dbgDriver = new SystemDebuggerDriver(
      JtagDriver(dut.io.jtag, TangConsoleYavgTop.clkFreq.toTime * 4)
    )
    private val ddrMem = new MemPlugin()
    private var ddrHandle: GowinDdr3SimModel.Handle = null

    override def reset(): Unit = {
      lastDdrMem = Some(ddrMem)
      checkRegions = dut.soc.platformConfig.linkerRegions
        .filter(r => r.name == "RAM" || r.name == "ROM")
        .map(_.mapping)
      dut.io.rxp #= true
      dbgSvc.debugger.dispatcher.headerShifter #= 0xff
      dut.clockDomain.forkStimulus(clockPeriod)
      dut.ddrCd.forkStimulus(hzToLong(TangConsoleYavgTop.ddrClkFreq))
      ddrHandle = GowinDdr3SimModel.attach(dut.io.ddr, dut.ddrCd, ddrMem, ddrSimConfig)
      dut.clockDomain.waitSampling(20)
      val flushAddr = dut.soc.host.get[SocCtrlService].map(c => c.baseAddr + c.statusOffset)
      dbgDriver.reset(flushReadAddr = flushAddr)
    }

    override def load(program: Program): Unit = {
      loadMode match {
        case SocTarget.LoadMode.Backdoor =>
          logger.info("preload DDR3 memory via simulation backdoor")
          RawMemLoader.load(ddrMem, program)
        case SocTarget.LoadMode.Jtag =>
          loadViaJtag(program)
      }

      dut.soc.host.list[UartService].foreach { uartSvc =>
        val initCfg = uartSvc.cfg.initConfig
        val parity = initCfg.parity match {
          case null | UartParityType.NONE => SocTarget.UartDecoder.Parity.None
          case UartParityType.EVEN        => SocTarget.UartDecoder.Parity.Even
          case UartParityType.ODD         => SocTarget.UartDecoder.Parity.Odd
        }
        val stopBits = initCfg.stop match {
          case null | UartStopType.ONE => 1
          case UartStopType.TWO        => 2
        }
        SocTarget.UartDecoder(
          dut.io.txp,
          hzToLong(HertzNumber(initCfg.baudrate)),
          dataBits = initCfg.dataLength + 1,
          parity = parity,
          stopBits = stopBits
        )
      }
    }

    override def start(startupPC: Long): Unit = {
      ddrHandle.resetStats()
      logger.info("launch kernel via SocCtrl MMIO over JTAG (Tang Console 138K DDR3 model)")
      val ctrl = dut.soc.host[SocCtrlService]
      val ctrlBase = ctrl.baseAddr.toLong
      dbgDriver.writeMem(ctrlBase + ctrl.startPcOffset, startupPC, 4)
      dbgDriver.writeMem(ctrlBase + ctrl.ctrlOffset, 1, 4)
    }

    private def loadViaJtag(program: Program): Unit = {
      var firstWordCheck: Option[(Long, BigInt)] = None

      logger.info("load program image over JTAG into DDR3")
      program.byteSegments.foreach { case (addr, data) =>
        var i = 0
        while (i < data.length) {
          val curAddr = addr + i
          val remaining = data.length - i
          val size =
            if (curAddr % 4 == 0 && remaining >= 4) 4
            else if (curAddr % 2 == 0 && remaining >= 2) 2
            else 1
          val dataWord = (0 until size).foldLeft(BigInt(0)) { case (acc, offset) =>
            acc | (BigInt(data(i + offset) & 0xff) << (offset * 8))
          }
          dbgDriver.writeMem(curAddr, dataWord, size)
          if (firstWordCheck.isEmpty && size == 4) firstWordCheck = Some((curAddr, dataWord))
          i += size
        }
      }

      firstWordCheck.foreach { case (addr, expected) =>
        val actual = dbgDriver.readMem(addr, 4)
        assert(
          actual == expected,
          s"JTAG DDR3 readback mismatch at 0x${addr.toHexString}: expected 0x${expected.toString(16)} got 0x${actual.toString(16)}"
        )
      }
    }
  }
}
