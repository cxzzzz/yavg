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
      SimTimeout(10_000_000_000L)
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
          assert(data.length % 4 == 0)
          assert(addr % 4 == 0)
          for (i <- 0.until(data.length, 4)) {
            val dataWord = (data(i + 3) & 0xff).toLong << 24 | (data(i + 2) & 0xff).toLong << 16 | (data(i + 1) & 0xff).toLong << 8 | (data(i) & 0xff).toLong
            dbgDriver.writeMem(addr + i, dataWord, 4)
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
        def apply(uartPin: Bool, baudPeriod: Long) = fork {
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
              (0 to 7).foreach { bitId =>
                if (uartPin.toBoolean)
                  buffer |= 1 << bitId
                sleep(baudPeriod)
              }

              if (uartPin.toBoolean != true) println("UART FRAME ERROR")
              else if (buffer.toChar != '\r') print(buffer.toChar)
            }
          }
        }
      }

      val uartMonitor = UartDecoder(dut.io.uart.txd,
        ((1 ps).toHertz / 115200).toLong
      )

      onSimEnd {
        if (simTime() >= 10_000_000_000L)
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
