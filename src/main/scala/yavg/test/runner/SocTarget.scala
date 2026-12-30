package yavg.test.runner

import scala.collection.mutable
import scala.language.postfixOps

import scribe.AnyLogging
import spinal.core.{Bool, HertzNumber, IntToBuilder}
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import spinal.lib.com.uart.{UartParityType, UartStopType}
import yavg.emu.CoreEmulator
import yavg.emu.ctx.core.RegFilePlugin
import yavg.emu.ctx.mem.{MemPlugin, MmioModel}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.soc.{
  JtagService,
  SocBusService,
  SocCtrlService,
  SocPlatformConfig,
  SocSlavePort,
  SocSlaveSimBackend,
  SystemDebuggerService,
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

  private[runner] object UartDecoder {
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
  override def mmioModelsOf(dut: YavgSoc): Seq[MmioModel] = dut.mmioModels

  override def patchDut(dut: YavgSoc): Unit = {
    SocSimLoader.patch(dut)
    dut.host[SystemDebuggerService].debugger.dispatcher.headerShifter.simPublic()
  }

  private var lastDut: Option[YavgSoc] = None
  private var lastExtMems: Map[SocSlavePort, MemPlugin] = Map.empty

  /** Post-halt checker verifying `a0` return code and bit-exact global RAM/ROM contents against
    * the golden [[CoreEmulator]] (used for kernels polling real 115200-baud UART TX status).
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

      lastDut match {
        case Some(dut) =>
          val checkRegions = dut.platformConfig.linkerRegions
            .filter(r => r.name == "RAM" || r.name == "ROM")
            .map(_.mapping)
          val slaves = dut.host[SocBusService].slaves.flatMap(s => s.simBackend.map(_ => s.mapping.get -> s))
          val ramBeatCache = mutable.HashMap[(SocSlavePort, Int), BigInt]()

          def readHwByte(addr: Long): Int = {
            val (mapping, slave) = slaves
              .find(_._1.hit(BigInt(addr)))
              .getOrElse(throw new IllegalStateException(f"No SoC memory slave covers 0x$addr%08x"))
            val localOff = (BigInt(addr) - mapping.base).toLong
            slave.simBackend.get match {
              case SocSlaveSimBackend.OnChipRam(ramFn) =>
                val ram = ramFn()
                val beatBytes = ram.width / 8
                val beatIdx = (localOff / beatBytes).toInt
                val byteInBeat = (localOff % beatBytes).toInt
                val beat = ramBeatCache.getOrElseUpdate((slave, beatIdx), ram.getBigInt(beatIdx))
                ((beat >> (byteInBeat * 8)) & 0xff).toInt
              case SocSlaveSimBackend.ExternalBmb(_) =>
                lastExtMems(slave).mem.getOrElse(localOff, 0) & 0xff
            }
          }

          val emuMem = emu.ctx.host[MemPlugin]
          val extAddrs = lastExtMems.iterator.flatMap { case (slave, mem) =>
            val base = slave.mapping.get.base.toLong
            mem.mem.keysIterator.map(_ + base)
          }
          val allAddrs = (emuMem.mem.keysIterator ++ extAddrs)
            .filter(addr => checkRegions.exists(_.hit(BigInt(addr))))
            .toSet
          var mismatches = 0
          var firstMsg = ""
          for (addr <- allAddrs) {
            val hwByte = readHwByte(addr)
            val swByte = emuMem.mem.getOrElse(addr, 0) & 0xff
            if (hwByte != swByte) {
              if (mismatches == 0) {
                firstMsg = f"SoC RAM/ROM mismatch at 0x$addr%08x: hw=0x$hwByte%02x, emu=0x$swByte%02x"
              }
              mismatches += 1
            }
          }
          if (mismatches > 0) {
            onFailure(s"$firstMsg (total $mismatches mismatched bytes)")
          } else {
            logger.info(s"SoC RAM/ROM + return-code check passed (${allAddrs.size} bytes verified, a0=$hwA0)")
          }
        case None =>
          onFailure("SocTarget was not initialized before resultChecker ran")
      }
    }
  }

  override def open(dut: YavgSoc): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val dbgSvc = dut.host[SystemDebuggerService]
    private val jtagSvc = dut.host[JtagService]
    private val dbgDriver = new SystemDebuggerDriver(JtagDriver(jtagSvc.jtagIo, clkFreq.toTime * 4))
    private var extMems: Map[SocSlavePort, MemPlugin] = Map.empty

    override def reset(): Unit = {
      lastDut = Some(dut)
      dut.host.list[UartService].foreach(_.uartIo.rxd #= true)
      // Prevent a FlowCCUnsafeByToggle boot transient from matching mem-cmd header 0x00
      dbgSvc.debugger.dispatcher.headerShifter #= 0xff
      cd.forkStimulus(clockPeriod)
      extMems = SocSimLoader.attachExternalMemories(dut, cd, extMemTiming)
      lastExtMems = extMems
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
      dbgDriver.writeMem(ctrlBase + ctrl.ctrlOffset, 1, 4)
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
