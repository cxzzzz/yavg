package yavg.test.runner

import spinal.core.fiber.Fiber
import spinal.core.sim._
import yavg.YavgCoreParam
import yavg.emu.ctx.mem.MemPlugin
import yavg.emu.CoreEmulator
import yavg.rtl.YavgSocket
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases._
import yavg.test.trace.{HardTrace, StreamingComparator, Trace, TraceEvent}

import java.util.concurrent.LinkedBlockingQueue

class SocketRunner(hwGen: => YavgSocket, emu: CoreEmulator) extends TestRunner {
  val cp = emu.ctx.host[YavgCoreParam]
  val mem = emu.ctx.host[MemPlugin]

  val compiledHw = SpinalSimConfig().withVcdWave.compile {
    val hw = hwGen
    Fiber.patch {
      hw.cores.foreach(_.host[RegfileService].getRegfileValue.simPublic())
      hw.cores.foreach(_.host[ScheduleService].getWarpStatusIf.simPublic())
    }
    hw
  }

  val supportedInstrs: Seq[yavg.isa.Instruction] = compiledHw.dut.cores.flatMap(
    _.host.list[ExecutePlugin].flatMap(_.instrs)
  ).toSeq

  protected def doSim(name: String, program: Program): Unit = {
    compiledHw.doSim(name) { dut =>
      emu.reset()

      mem.addSupportedInstrs(supportedInstrs)
      program.code.foreach { case (addr, instrs) =>
        mem.writeInstrs(addr, instrs)
      }
      program.data.foreach { case (addr, data) =>
        mem.write(addr, data)
      }
      emu.run(program.startupPC)

      scribe.Logger.root.withModifier(SimLoggerModifier).replace()
      mem.reset()
      mem.addSupportedInstrs(supportedInstrs)
      program.code.foreach { case (addr, instrs) =>
        mem.writeInstrs(addr, instrs)
      }
      program.data.foreach { case (addr, data) =>
        mem.write(addr, data)
      }

      val cd = dut.clockDomain
      SimTimeout(10_000_000)
      cd.forkStimulus(10)

      // 创建 comparators 并订阅 hwTrace
      val simTraces = emu.ctx.host.list[Trace[_ <: TraceEvent]]
      val hwTraces = dut.cores.map(_.host.list[HardTrace[_ <: TraceEvent]]).flatten
      val comparators = (simTraces zip hwTraces).map { case (simTrace, hwTrace) =>
        val comparator = new StreamingComparator[TraceEvent](simTrace.events.toSeq.asInstanceOf[Seq[TraceEvent]], 8)
        hwTrace.asInstanceOf[HardTrace[TraceEvent]].subscribe { event =>
          comparator.check(event).foreach { diff =>
            simFailure(s"Trace mismatch: $diff")
          }
        }
        comparator
      }.toSeq

      dut.cores.foreach(
        _.host.list[HardTrace[_]].foreach(_.record())
      )

      val baseDcrSetter = fork {
        dut.io.baseDcrs.valid #= false
        cd.waitSampling(10)
        dut.io.baseDcrs.valid #= true
        dut.io.baseDcrs.startupPC #= program.startupPC
        cd.waitSamplingWhere(dut.io.baseDcrs.ready.toBoolean)
        dut.io.baseDcrs.valid #= false
      }

      val memMonitor = {
        val memIf = dut.io.mem
        val dataByte = memIf.req.data.getBitsWidth / 8
        val reqQueue = new LinkedBlockingQueue[Tuple4[Long, BigInt, Boolean, BigInt]]()
        val reqMonitor = fork {
          memIf.req.ready #= true
          while (true) {
            cd.waitSamplingWhere(memIf.req.valid.toBoolean && memIf.req.ready.toBoolean)
            val addr = memIf.req.address.toLong
            val tag = memIf.req.tag.toBigInt
            val write = memIf.req.write.toBoolean
            val data = memIf.req.data.toBigInt
            val strb = memIf.req.mask.toBigInt
            this.logger.trace(s"recv req: addr=${addr}, tag=${tag}, write=${write}, mask=0b${strb.toString(2)}, data = 0x${data.toString(16)}")
            if (write) {
              mem.write(addr, dataByte, data, strb = strb)
            } else {
              reqQueue.put((addr, tag, write, data))
            }
          }
        }
        val rspDriver = fork {
          memIf.rsp.valid #= false
          while (true) {
            if (reqQueue.size > 0) {
              val (addr, tag, write, data) = reqQueue.poll()
              val rspData = mem.read(addr, dataByte)
              this.logger.trace(s"send rsp: addr=${addr}, tag=${tag}, data=0x${rspData.toString(16)}")
              memIf.rsp.valid #= true
              memIf.rsp.data #= rspData
              memIf.rsp.tag #= tag
              cd.waitSamplingWhere(memIf.rsp.ready.toBoolean)
              memIf.rsp.valid #= false
            } else {
              cd.waitSampling()
            }
          }
        }
      }

      val busyMonitor = fork {
        val schs = dut.cores.map(_.host[ScheduleService])
        cd.waitSampling(10)
        cd.waitSamplingWhere(schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSamplingWhere(!schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSampling(2000)
        this.logger.info("sim end")
        simSuccess()
      }

      onSimEnd {
        if (simTime() >= 10_000_000) {
          simFailure(s"timeout after ${simTime()}")
        }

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
