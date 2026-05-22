package yavg.test.runner

import spinal.core.{Bool, IntToBuilder}
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import yavg.YavgCoreParam
import yavg.emu.ctx.mem.MemPlugin
import yavg.emu.TopEmulator
import yavg.rtl.YavgTop
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases._
import yavg.test.trace.{HardTrace, StreamingComparator, Trace, TraceEvent}

import scala.language.postfixOps

class TopRunner(hwGen: => YavgTop, emu: TopEmulator) extends TestRunner {
  val cp = emu.ctx.host[YavgCoreParam]
  val emuMem = emu.ctx.host[MemPlugin]

  val compiledHw = SpinalSimConfig().withVcdWave.compile {
    val hw = hwGen
    Fiber.patch {
      hw.socket.cores.foreach(_.host[RegfileService].getRegfileValue.simPublic())
      hw.socket.cores.foreach(_.host[ScheduleService].getWarpStatusIf.simPublic())
    }
    hw
  }

  val supportedInstrs: Seq[yavg.isa.Instruction] = compiledHw.dut.socket.cores.flatMap(
    _.host.list[ExecutePlugin].flatMap(_.instrs)
  ).toSeq

  protected def doSim(name: String, program: Program): Unit = {
    compiledHw.doSim(name) { dut =>
      emu.reset()

      emuMem.addSupportedInstrs(supportedInstrs)
      program.code.foreach { case (addr, instrs) =>
        emuMem.writeInstrs(addr, instrs)
      }
      program.data.foreach { case (addr, data) =>
        emuMem.write(addr, data)
      }
      emu.run(program.startupPC)

      scribe.Logger.root.withModifier(SimLoggerModifier).replace()

      val cd = dut.clockDomain
      val kernelTimeout = 100_000_000_000L
      var kernelStartTime = 0L
      cd.forkStimulus(50 ns)

      // 创建 comparators 并订阅 hwTrace
      val simTraces = emu.ctx.host.list[Trace[_ <: TraceEvent]]
      val hwTraces = dut.socket.cores.map(_.host.list[HardTrace[_ <: TraceEvent]]).flatten
      val comparators = (simTraces zip hwTraces).map { case (simTrace, hwTrace) =>
        val comparator = new StreamingComparator[TraceEvent](simTrace.events.toSeq.asInstanceOf[Seq[TraceEvent]], 8)
        hwTrace.asInstanceOf[HardTrace[TraceEvent]].subscribe { event =>
          comparator.check(event).foreach { diff =>
            simFailure(s"Trace mismatch: $diff")
          }
        }
        comparator
      }.toSeq

      dut.socket.cores.foreach(
        _.host.list[HardTrace[_]].foreach(_.record())
      )

      val dbgDriver = new SystemDebuggerDriver(JtagDriver(dut.io.jtag, 200 ns))
      dbgDriver.reset()

      this.logger.info("load init data using debugger driver")
      val memSetter = {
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
            i += size
          }
        }

        this.logger.info("load instructions using debugger driver")
        program.code.foreach { case (addr, instrs) =>
          var a = 0
          instrs.zipWithIndex.foreach { case (instr, i) =>
            assert(instr.width == 32)
            dbgDriver.writeMem(addr + a, instr.encode(), 4)
            a += 4
          }
        }
      }

      this.logger.info("load base DCRs using debugger driver")
      val baseDcrSetter = {
        val tp = dut.tp
        val baseDcrsAddr = tp.sysCtrlMap.base
        dbgDriver.writeMem(baseDcrsAddr + 4, program.startupPC, 4)
        dbgDriver.writeMem(baseDcrsAddr + 0, 1, 4)
        kernelStartTime = simTime()
        SimTimeout(kernelTimeout)
      }

      val busyMonitor = fork {
        val schs = dut.socket.cores.map(_.host[ScheduleService])
        cd.waitSampling(10)
        cd.waitSamplingWhere(schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSamplingWhere(!schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSampling(2000)
        this.logger.info("sim end")
        simSuccess()
      }

      object UartDecoder {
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

      val uartMonitor = UartDecoder(dut.io.uart.txd,
        ((1 ps).toHertz / 115200).toLong,
        dataBits = 8,
        parity = UartDecoder.Parity.Even,
        stopBits = 1,
      )

      onSimEnd {
        if (kernelStartTime != 0 && simTime() - kernelStartTime >= kernelTimeout)
          simFailure(s"timeout after ${simTime()}")

        val checkTrace = {
          comparators.foreach { comparator =>
            val remaining = comparator.finish()
            assert(remaining.isEmpty, s"Unmatched reference events: ${remaining.mkString(", ")}")
          }
        }
      }

      busyMonitor.join()

      scribe.Logger.resetRoot()
    }
  }
}
