package yavg.test.singlekernel.socket

import scribe.AnyLogging
import spinal.core.fiber.Fiber
import spinal.core.sim._
import yavg.YavgCoreParam
import yavg.ctx.mem.MemPlugin
import yavg.rtl.YavgSocket
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.sim.CoreSimulator
import yavg.test.singlekernel.{BinTestbench, DirectInstrTestbench, SingleInstrTestbench, SingleKernelTestbench}
import yavg.test.singlekernel.core.SimLoggerModifier
import yavg.trace.{HardTrace, Trace, TraceEvent}

import java.util.concurrent.LinkedBlockingQueue

abstract class SocketTestbench(hwGen: => YavgSocket, sim:CoreSimulator) extends SingleKernelTestbench {
  val cp = sim.ctx.host[YavgCoreParam]
  val simMem = sim.ctx.host[MemPlugin]

  val hwMem = new MemPlugin()
  val compiledHw = SpinalSimConfig().withVcdWave.compile{
    val hw = hwGen
    Fiber.patch {
      hw.cores.foreach(_.host[RegfileService].getRegfileValue.simPublic())
      hw.cores.foreach(_.host[ScheduleService].getWarpStatusIf.simPublic())
    }
    hw
  }

  val supportedInstrs = compiledHw.dut.cores.flatMap(
    _.host.list[ExecutePlugin].flatMap(_.instrs)
  )

  def doSim(timeout: Long = 0, name: String = "test"): Unit = {

    compiledHw.doSim(name) {
      //golden.ctx.schedule.setupCheck(core.host[ScheduleService])
      //golden.ctx.regfile.setupCheck(core.host[RegfileService])
      dut => {
        sim.reset()

        simMem.addSupportedInstrs(supportedInstrs)
        if(defaultInstr.nonEmpty) simMem.setDefaultInstr(defaultInstr.get)
        instrs.foreach(instr => simMem.writeInstrs(instr._1, instr._2))
        initData.foreach{case (addr, data) => simMem.write(addr, data)}
        sim.run(startupPC)

        scribe.Logger.root.withModifier(SimLoggerModifier).replace()
        hwMem.reset()
        hwMem.addSupportedInstrs(supportedInstrs)
        if(defaultInstr.nonEmpty) hwMem.setDefaultInstr(defaultInstr.get)
        instrs.foreach(instr => hwMem.writeInstrs(instr._1, instr._2))
        initData.foreach{case (addr, data) => hwMem.write(addr, data)}

        val cd = dut.clockDomain
        if (timeout > 0) SimTimeout(timeout)
        cd.forkStimulus(10)

        dut.cores.foreach(
          _.host.list[HardTrace[_]].foreach(_.record())
        )

        val baseDcrSetter = fork {
          dut.io.baseDcrs.valid #= false
          cd.waitSampling(10)
          dut.io.baseDcrs.valid #= true
          dut.io.baseDcrs.startupPC #= startupPC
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
                hwMem.write(addr, dataByte, data, strb = strb)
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
                val rspData = hwMem.read(addr, dataByte)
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
          if(timeout > 0 && simTime() >= timeout)
            simFailure(s"timeout after ${timeout}")

          val checkTrace = {
            val simTraces = sim.ctx.host.list[Trace[_ <: TraceEvent]]
            val hwTraces = dut.cores.map(_.host.list[HardTrace[_ <: TraceEvent]]).flatten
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

class SocketSingleTestbench(hwGen: => YavgSocket, sim:CoreSimulator) extends SocketTestbench(hwGen, sim) with SingleInstrTestbench
class SocketBinTestbench(hwGen: => YavgSocket, sim:CoreSimulator) extends SocketTestbench(hwGen, sim) with BinTestbench
class SocketDirectInstrTestbench(hwGen: => YavgSocket, sim:CoreSimulator) extends SocketTestbench(hwGen, sim) with DirectInstrTestbench
