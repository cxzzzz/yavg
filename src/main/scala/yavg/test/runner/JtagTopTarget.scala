package yavg.test.runner

import scribe.AnyLogging
import spinal.core.{Bool, IntToBuilder}
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import yavg.rtl.YavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

import scala.language.postfixOps

object JtagTopTarget {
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
      require(dataBits > 0 && dataBits <= 8, s"Unsupported UART dataBits: $dataBits")
      require(stopBits > 0, s"Unsupported UART stopBits: $stopBits")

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
          (0 until stopBits).foreach { _ =>
            if (uartPin.toBoolean != true) stopError = true
            sleep(baudPeriod)
          }

          if (stopError) println("UART FRAME ERROR")
          else if (buffer.toChar != '\r') print(buffer.toChar)
        }

        waitUntil(uartPin.toBoolean == true)
      }
    }
  }
}

/**
 * Simulation target for YavgTop (YavgSoc + JTAG SystemDebugger).
 *
 * Always patches SoC RAMs for backdoor access so derived `SimRunner.copy(target = ...)`
 * instances can freely switch between `LoadMode.Backdoor` and `LoadMode.Jtag` while
 * sharing a single compiled Verilator binary.
 */
case class JtagTopTarget(
  loadMode: JtagTopTarget.LoadMode = JtagTopTarget.LoadMode.Backdoor
) extends AnyLogging with SimTarget[YavgTop] {
  override def coresOf(dut: YavgTop): Seq[YavgCore] = dut.socket.cores
  override def clockPeriod: Long = timeToLong(50 ns)

  override def patchDut(dut: YavgTop): Unit = {
    SocBackdoorLoader.patch(dut.soc)
    dut.sysCtrl.sysDbg.debugger.dispatcher.headerShifter.simPublic()
  }

  override def open(dut: YavgTop): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val dbgDriver = new SystemDebuggerDriver(JtagDriver(dut.io.jtag, 200 ns))

    override def reset(): Unit = {
      // Prevent a FlowCCUnsafeByToggle boot transient from matching mem-cmd header 0x00
      dut.sysCtrl.sysDbg.debugger.dispatcher.headerShifter #= 0xff
      cd.forkStimulus(50 ns)
      cd.waitSampling(5)
      dbgDriver.reset()
    }

    override def load(program: Program): Unit = {
      loadMode match {
        case JtagTopTarget.LoadMode.Backdoor =>
          logger.info("preload memory via simulation backdoor")
          SocBackdoorLoader.load(dut.soc, program)
        case JtagTopTarget.LoadMode.Jtag =>
          loadViaJtag(program)
      }

      JtagTopTarget.UartDecoder(
        dut.io.uart.txd,
        ((1 ps).toHertz / 115200).toLong,
        dataBits = 8,
        parity = JtagTopTarget.UartDecoder.Parity.Even,
        stopBits = 1,
      )
    }

    override def start(startupPC: Long): Unit = {
      logger.info("load base DCRs using debugger driver")
      val baseDcrsAddr = dut.tp.sysCtrlMap.base
      dbgDriver.writeMem(baseDcrsAddr + 4, startupPC, 4)
      dbgDriver.writeMem(baseDcrsAddr + 0, 1, 4)
    }

    private def loadViaJtag(program: Program): Unit = {
      var firstWordCheck: Option[(Long, BigInt)] = None

      logger.info("load init data using debugger driver")
      program.data.foreach { case (addr, data) =>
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

      logger.info("load instructions using debugger driver")
      program.code.foreach { case (addr, instrs) =>
        var a = 0
        instrs.foreach { instr =>
          assert(instr.width == 32)
          val word = instr.encode() & 0xffffffffL
          dbgDriver.writeMem(addr + a, word, 4)
          if (firstWordCheck.isEmpty) firstWordCheck = Some((addr + a, word))
          a += 4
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
