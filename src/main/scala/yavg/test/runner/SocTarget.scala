package yavg.test.runner

import scala.language.postfixOps

import scribe.AnyLogging
import spinal.core.{Bool, HertzNumber, IntToBuilder}
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import spinal.lib.com.uart.{UartParityType, UartStopType}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.soc.{
  JtagService,
  SocCtrlService,
  SocPlatformConfig,
  SocSlavePort,
  UartService,
  YavgSoc,
  YavgSocketService
}
import yavg.test.cases.Program

object SocTarget {
  sealed trait LoadMode
  object LoadMode {
    case object Backdoor extends LoadMode
    case object Jtag extends LoadMode
  }

  private object UartDecoder {
    sealed trait Parity
    object Parity {
      case object None extends Parity
      case object Even extends Parity
      case object Odd extends Parity
    }

    def apply(
      uartPin: Bool,
      baudPeriod: Long,
      dataBits: Int = 8,
      parity: Parity = Parity.None,
      stopBits: Int = 1,
    ) = fork {
      sleep(1) // Wait boot signals propagation
      waitUntil(uartPin.toBoolean == true)

      while (true) {
        waitUntil(uartPin.toBoolean == false)
        sleep(baudPeriod / 2)

        if (uartPin.toBoolean != false) {
          println("UART FRAME ERROR")
        } else {
          sleep(baudPeriod)

          var buffer = 0
          (0 until dataBits).foreach { bitId =>
            if (uartPin.toBoolean)
              buffer |= 1 << bitId
            sleep(baudPeriod)
          }

          parity match {
            case Parity.None =>
            case Parity.Even | Parity.Odd =>
              val parityBit = uartPin.toBoolean
              val dataHasOddOnes = (Integer.bitCount(buffer) & 1) == 1
              val expectedParity = parity match {
                case Parity.Even => dataHasOddOnes
                case Parity.Odd => !dataHasOddOnes
                case Parity.None => false
              }
              if (parityBit != expectedParity) println("UART PARITY ERROR")
              sleep(baudPeriod)
          }

          var stopError = false
          (0 until stopBits).foreach { bitIdx =>
            if (uartPin.toBoolean != true) stopError = true
            if (bitIdx + 1 < stopBits) sleep(baudPeriod)
          }

          if (stopError) println("UART FRAME ERROR")
          else if (buffer.toChar != '\r') print(buffer.toChar)
        }

        waitUntil(uartPin.toBoolean == true)
      }
    }
  }
}

/** Simulation target for plugin-based [[YavgSoc]] equipped with [[yavg.rtl.soc.JtagPlugin]].
  *
  * Automatically patches on-chip RAMs for backdoor preload and attaches `BmbSimResponder`
  * instances to any exported `BmbMemPortPlugin` external memory ports.
  */
case class SocTarget(
  loadMode: SocTarget.LoadMode = SocTarget.LoadMode.Backdoor,
  clkFreq: HertzNumber = 20 MHz,
  extMemTiming: () => BmbSimResponder.Timing = () => BmbSimResponder.Timing.Ideal
) extends AnyLogging with SimTarget[YavgSoc] {
  override def coresOf(dut: YavgSoc): Seq[YavgCore] =
    dut.host.list[YavgSocketService].flatMap(_.cores).toSeq

  override def clockPeriod: Long = hzToLong(clkFreq)
  override def clockFrequency: Option[HertzNumber] = Some(clkFreq)
  override def platformConfigOf(dut: YavgSoc): SocPlatformConfig = dut.platformConfig
  override def createEmulator(dut: YavgSoc): CoreEmulator = {
    val cores = coresOf(dut)
    require(cores.size == 1, s"CoreEmulator expects 1 core, got ${cores.size}")
    new CoreEmulator(new YavgCoreContext(cores.head.cp, dut.mmioModels))
  }

  override def patchDut(dut: YavgSoc): Unit = {
    SocSimLoader.patch(dut)
    dut.host[JtagService].debugger.debugger.dispatcher.headerShifter.simPublic()
  }

  override def open(dut: YavgSoc): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val jtagSvc = dut.host[JtagService]
    private val dbgDriver = new SystemDebuggerDriver(JtagDriver(jtagSvc.jtagIo, clkFreq.toTime * 4))
    private var extMems: Map[SocSlavePort, MemPlugin] = Map.empty

    override def reset(): Unit = {
      // Prevent a FlowCCUnsafeByToggle boot transient from matching mem-cmd header 0x00
      jtagSvc.debugger.debugger.dispatcher.headerShifter #= 0xff
      cd.forkStimulus(clockPeriod)
      extMems = SocSimLoader.attachExternalMemories(dut, cd, extMemTiming)
      cd.waitSampling(5)
      val flushAddr = dut.host.get[SocCtrlService].map(c => c.baseAddr + c.statusOffset)
      dbgDriver.reset(flushReadAddr = flushAddr)
    }

    override def load(program: Program): Unit = {
      loadMode match {
        case SocTarget.LoadMode.Backdoor =>
          logger.info("preload memory via simulation backdoor")
          SocSimLoader.preload(dut, program, extMems)
        case SocTarget.LoadMode.Jtag =>
          loadViaJtag(program)
      }

      dut.host.list[UartService].foreach { uartSvc =>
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
          uartSvc.uartIo.txd,
          hzToLong(HertzNumber(initCfg.baudrate)),
          dataBits = initCfg.dataLength + 1,
          parity = parity,
          stopBits = stopBits
        )
      }
    }

    override def start(startupPC: Long): Unit = {
      logger.info("launch kernel via SocCtrl MMIO over JTAG")
      val ctrl = dut.host[SocCtrlService]
      val ctrlBase = ctrl.baseAddr.toLong
      dbgDriver.writeMem(ctrlBase + ctrl.startPcOffset, startupPC, 4)
      dbgDriver.writeMem(ctrlBase + ctrl.statusOffset, 1, 4)
    }

    private def loadViaJtag(program: Program): Unit = {
      var firstWordCheck: Option[(Long, BigInt)] = None

      logger.info("load program image using debugger driver")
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
          s"JTAG readback mismatch at 0x${addr.toHexString}: expected 0x${expected.toString(16)} got 0x${actual.toString(16)}"
        )
      }
    }
  }
}
