package yavg.test.kernel

import scribe.AnyLogging
import spinal.core.{Bool, IntToBuilder}
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver
import spinal.lib.com.uart.sim.UartDecoder
import yavg.YavgCoreParam
import yavg.ctx.mem.MemPlugin
import yavg.emu.{CoreEmulator, TopEmulator}
import yavg.rtl.{YavgSocket, YavgTop}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.kernel.base.{BinKernelSupport, DirectInstrKernelSupport, KernelTestbench, SingleInstrKernelSupport}
import yavg.test.lib.SystemDebuggerDriver
import yavg.trace.{HardTrace, Trace, TraceEvent}

import java.util.concurrent.LinkedBlockingQueue
import scala.language.postfixOps

abstract class TopTestbench(hwGen: => YavgTop, emu: TopEmulator) extends KernelTestbench {
  val cp = emu.ctx.host[YavgCoreParam]
  val emuMem = emu.ctx.host[MemPlugin]

  val compiledHw = SpinalSimConfig().withVcdWave.compile{
    val hw = hwGen
    Fiber.patch {
      hw.socket.cores.foreach(_.host[RegfileService].getRegfileValue.simPublic())
      hw.socket.cores.foreach(_.host[ScheduleService].getWarpStatusIf.simPublic())
    }
    hw
  }

  val supportedInstrs = compiledHw.dut.socket.cores.flatMap(
    _.host.list[ExecutePlugin].flatMap(_.instrs)
  )

  def doSim(timeout: Long = 0, name: String = "test"): Unit = {

    compiledHw.doSim(name) {
      //golden.ctx.schedule.setupCheck(core.host[ScheduleService])
      //golden.ctx.regfile.setupCheck(core.host[RegfileService])
      dut => {
        emu.reset()

        emuMem.addSupportedInstrs(supportedInstrs)
        if(defaultInstr.nonEmpty) emuMem.setDefaultInstr(defaultInstr.get)
        instrs.foreach(instr => emuMem.writeInstrs(instr._1, instr._2))
        initData.foreach{case (addr, data) => emuMem.write(addr, data)}
        emu.run(startupPC)

        scribe.Logger.root.withModifier(SimLoggerModifier).replace()

        val cd = dut.clockDomain
        if (timeout > 0) SimTimeout(timeout)
        cd.forkStimulus(50 ns)

        dut.socket.cores.foreach(
          _.host.list[HardTrace[_]].foreach(_.record())
        )

        val dbgDriver = new SystemDebuggerDriver( JtagDriver(dut.io.jtag, 200 ns))
        dbgDriver.reset()

        this.logger.info("load init data using debugger driver")
        val memSetter = {
          initData.foreach{
            case (addr, data) => {
              assert(data.length % 4 == 0)
              assert(addr % 4 == 0)
              for(i <- 0.until(data.length, 4)){
                val dataWord = (data(i + 3) & 0xff).toLong << 24 | (data(i + 2) & 0xff).toLong << 16 | (data(i + 1) & 0xff).toLong << 8 | (data(i) & 0xff).toLong
                dbgDriver.writeMem(addr + i, dataWord, 4)
              }
            }
          }

          if(defaultInstr.nonEmpty){
            this.logger.warn(s"defaultInstr ${defaultInstr.get} not supported, drop it")
          }

          this.logger.info("load instructions using debugger driver")
          instrs.foreach{
            case (addr, instrs) => {
              var a = 0
              instrs.zipWithIndex.foreach{
                case (instr, i) => {
                  assert(instr.width == 32)
                  dbgDriver.writeMem(addr + a, instr.encode(), 4)
                  a += 4
                }
              }
            }
          }
        }

        this.logger.info("load base DCRs using debugger driver")
        val baseDcrSetter = {
          val tp = dut.tp
          val baseDcrsAddr = tp.sysCtrlMap.base
          dbgDriver.writeMem(baseDcrsAddr+4 , startupPC, 4)
          dbgDriver.writeMem(baseDcrsAddr+0 , 1, 4)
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
          def apply(uartPin : Bool, baudPeriod : Long) = fork{
            sleep(1) //Wait boot signals propagation
            waitUntil(uartPin.toBoolean == true)

            while(true) {
              println("here")
              waitUntil(uartPin.toBoolean == false)
              sleep(baudPeriod/2)
              println("here2")

              if(uartPin.toBoolean != false) {
                println("UART FRAME ERROR")
              }
              else {
                println(s">>>>> simTime() = ${simTime()}")
                sleep(baudPeriod)
                println(s"<<<<< simTime() = ${simTime()}")

                var buffer = 0
                (0 to 7).foreach { bitId =>
                  if (uartPin.toBoolean)
                    buffer |= 1 << bitId
                  sleep(baudPeriod)
                }

                if (uartPin.toBoolean != true) println("UART FRAME ERROR") else if (buffer.toChar != '\r') print(buffer.toChar)
              }
            }
          }
        }


        val uartMonitor = UartDecoder(dut.io.uart.txd,
          //(20 MHz).toLong / 115200
          ((1 ps).toHertz / 115200).toLong
        )

        onSimEnd {
          if(timeout > 0 && simTime() >= timeout)
            simFailure(s"timeout after ${timeout}")

          val checkTrace = {
            val simTraces = emu.ctx.host.list[Trace[_ <: TraceEvent]]
            val hwTraces = dut.socket.cores.map(_.host.list[HardTrace[_ <: TraceEvent]]).flatten
            for((simTrace, hwTrace) <- simTraces zip hwTraces){
              val diffs = TraceEvent.diffWithTolerance(simTrace.events.toSeq, hwTrace.events.toSeq,8)
              for((group, diff) <- diffs){
                assert(diff.isEmpty, s"found diff in group ${group}: ${diff.mkString(", ")}")
              }
            }
          }
        }

        busyMonitor.join()

        scribe.Logger.resetRoot()
      }
    }
  }
}

class TopSingleKernelTestbench(hwGen: => YavgTop, emu: TopEmulator) extends TopTestbench(hwGen, emu) with SingleInstrKernelSupport
class TopBinKernelTestbench(hwGen: => YavgTop, emu: TopEmulator) extends TopTestbench(hwGen, emu) with BinKernelSupport
class TopDirectInstrKernelTestbench(hwGen: => YavgTop, emu: TopEmulator) extends TopTestbench(hwGen, emu) with DirectInstrKernelSupport
