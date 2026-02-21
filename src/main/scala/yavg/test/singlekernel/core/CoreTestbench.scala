package yavg.test.singlekernel.core

import scribe._
import scribe.message.LoggableMessage
import scribe.modify.LogModifier
import spinal.core.assert
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.sim.SimManagerContext
import yavg.ctx.mem.MemPlugin
import yavg.isa.Yavg._
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.sim.CoreSimulator
import yavg.test.singlekernel.{BinTestbench, SingleInstrTestbench, SingleKernelTestbench}
import yavg.trace.{HardTrace, Trace, TraceEvent}
import yavg.{YavgCoreParam, ctx}

import java.util.concurrent.LinkedBlockingQueue

object SimLoggerModifier extends LogModifier {
  override def priority: Priority = Priority.High

  override def apply(record: LogRecord): Option[LogRecord] = {
    val newMessages =  if(SimManagerContext.current != null) {
        LoggableMessage.string2Message(s"[$simTime]\t") +: record.messages
      } else {
        record.messages
      }
    Some(record.copy(level = record.level, messages = newMessages))
  }

  override def id: String = "PrefixModifier"
  override def withId(id: String): LogModifier = ???
}


abstract class CoreBasicTestbench(hwGen: => YavgCore, sim:CoreSimulator) extends SingleKernelTestbench {
  val cp = sim.ctx.host[YavgCoreParam]
  val simMem = sim.ctx.host[MemPlugin]

  val hwMem = new MemPlugin()

  val compiledHw = SpinalSimConfig().withVcdWave.compile{
    val hw = hwGen
    Fiber.patch {
      hw.host[RegfileService].getRegfileValue.simPublic()
      hw.host[ScheduleService].getWarpStatusIf.simPublic()
    }
    hw
  }

  val supportedInstrs = compiledHw.dut.host.list[ExecutePlugin].flatMap(_.instrs)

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
        dut.host.list[HardTrace[_]].foreach(_.record())

        val baseDcrSetter = fork {
          val baseDcrs = dut.host[ScheduleService].baseDcrsIf
          baseDcrs.valid #= false
          cd.waitSampling(10)
          baseDcrs.valid #= true
          baseDcrs.startupPC #= startupPC
          cd.waitSamplingWhere(baseDcrs.ready.toBoolean)
          baseDcrs.valid #= false
        }

        val iCacheMonitor = {
          val iCacheIf = dut[FetchService].memIf
          val reqQueue = new LinkedBlockingQueue[Tuple2[Long, Tuple1[BigInt]]]()
          val reqMonitor = fork {
            iCacheIf.req.ready #= true
            while (true) {
              cd.waitSamplingWhere(iCacheIf.req.valid.toBoolean && iCacheIf.req.ready.toBoolean)
              val addr = iCacheIf.req.address.toLong
              val tag = Tuple1(iCacheIf.req.tag.wid.toBigInt)
              this.logger.trace(s"recv req: addr=${addr}, tag=${tag}")
              reqQueue.put((addr, tag))
            }
          }

          val rspDriver = fork {
            iCacheIf.rsp.valid #= false
            while (true) {
              if (reqQueue.size > 0) {
                val (addr, tag) = reqQueue.poll()
                val rspData = hwMem.readInstr(addr)
                this.logger.trace(s"send rsp: addr=${addr}, tag=${tag}, instr=${rspData}, instr.encode=0x${rspData.encode().toString(16)}")
                iCacheIf.rsp.valid #= true
                iCacheIf.rsp.data #= rspData.encode()
                iCacheIf.rsp.tag.wid #= tag._1
                cd.waitSamplingWhere(iCacheIf.rsp.ready.toBoolean)
                iCacheIf.rsp.valid #= false
              } else {
                cd.waitSampling()
              }
            }
          }
        }

        val dCacheMonitor = {
          val memIf = dut[LoadStoreService].memIf
          val dataByte = memIf(0).req.data.getBitsWidth / 8
          (for (i <- 0 until memIf.size) yield {
            val reqQueue = new LinkedBlockingQueue[Tuple4[Long, BigInt, Boolean, BigInt]]()
            val reqMonitor = fork {
              memIf(i).req.ready #= true
              while (true) {
                cd.waitSamplingWhere(memIf(i).req.valid.toBoolean && memIf(i).req.ready.toBoolean)
                val addr = memIf(i).req.address.toLong
                val tag = memIf(i).req.tag.toBigInt
                val write = memIf(i).req.write.toBoolean
                val data = memIf(i).req.data.toBigInt
                val strb = memIf(i).req.mask.toBigInt
                this.logger.trace(s"recv req: addr=${addr}, tag=${tag}, write=${write}, mask=0b${strb.toString(2)}, data = 0x${data.toString(16)}")
                if (write) {
                  hwMem.write(addr, dataByte, data, strb = strb)
                } else {
                  reqQueue.put((addr, tag, write, data))
                }
              }
            }

            val rspDriver = fork {
              memIf(i).rsp.valid #= false
              while (true) {
                if (reqQueue.size > 0) {
                  val (addr, tag, write, data) = reqQueue.poll()
                  assert(write == false)
                  val rspData = hwMem.read(addr, dataByte)
                  this.logger.trace(s"send rsp: addr=${addr}, tag=${tag}, data=0x${rspData.toString(16)}")
                  memIf(i).rsp.valid #= true
                  memIf(i).rsp.data #= rspData
                  memIf(i).rsp.tag #= tag
                  cd.waitSamplingWhere(memIf(i).rsp.ready.toBoolean)
                  memIf(i).rsp.valid #= false
                } else {
                  cd.waitSampling()
                }
              }
            }
          })
        }

        val busyMonitor = fork {
          val sch = dut.host[ScheduleService]
          cd.waitSampling(10)
          cd.waitSamplingWhere(sch.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _))
          cd.waitSamplingWhere(!sch.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _))
          cd.waitSampling(2000)
          this.logger.info("sim end")
          simSuccess()
        }

        onSimEnd {

          val checkTrace = {
            val simTraces = sim.ctx.host.list[Trace[_ <: TraceEvent]]
            //println(simTraces(0).events)
            val hwTraces = dut.host.list[HardTrace[_ <: TraceEvent]]
            for((simTrace, hwTrace) <- simTraces zip hwTraces){
              val diffs = TraceEvent.diffWithTolerance(simTrace.events.toSeq, hwTrace.events.toSeq,8)
              for((group, diff) <- diffs){
                assert(diff.isEmpty, s"found diff in group ${group}: ${diff.mkString(", ")}")
              }
            }
          }

          val checkRegfile = {
            val hwRegfileValue = dut.host[RegfileService].getRegfileValue
            val simRegfile = sim.ctx.host[ctx.core.RegFilePlugin]
            for (warpId <- 0 until cp.warpNum) {
              for (threadId <- 0 until cp.threadNumPerWarp) {
                for (addr <- 0 until cp.gpRegisterNum) {
                  val hwValue = hwRegfileValue(warpId)(threadId)(addr).toBigInt
                  val swValue = simRegfile.read(warpId)(threadId)(addr)
                  if (hwValue != swValue) {
                    //this.logger.error(s"check regfile value fail, warpId=${warpId}, threadId=${threadId}, addr=${addr}, hwValue=${hwValue}, swValue=${swValue}")
                    simFailure(s"check regfile value fail, warpId=${warpId}, threadId=${threadId}, addr=${addr}, hwValue=${hwValue}, swValue=${swValue}")
                  }
                }
              }
            }
            this.logger.info(s"check regfile value pass")
          }
          val checkSchedule = {
            val hwWarpStatusIf = dut.host[ScheduleService].getWarpStatusIf
            val simSchedule = sim.ctx.host[ctx.core.SchedulePlugin]

            val hwActiveWarps = hwWarpStatusIf.activeWarps.toBigInt
            val hwWarpPCs = hwWarpStatusIf.warpPCs.map(_.toBigInt)
            for (warpId <- 0 until cp.warpNum) {
              val hwWarpActive = (((hwActiveWarps >> warpId) & 1) != 0)
              val swWarpActive = simSchedule.activeWarps(warpId).get

              if (hwWarpActive != swWarpActive) this.logger.error(s"warp $warpId active status error, hardware: ${hwWarpActive}, simulator: ${swWarpActive}")
              if (swWarpActive && hwWarpPCs(warpId) != simSchedule.warpPCs(warpId).get) this.logger.error(s"warp $warpId pc error, hardware: ${hwWarpPCs(warpId)}, simulator: ${simSchedule.warpPCs(warpId).get}")

              val hwThreadActives = hwWarpStatusIf.activeThreads(warpId).toBigInt
              for (threadId <- 0 until cp.threadNumPerWarp) {
                val hwThreadActive = ((hwThreadActives >> threadId) & 1) != 0
                val swThreadActive = simSchedule.activeThreads(warpId)(threadId).get
                if (swThreadActive != hwThreadActive) {
                  //this.logger.error(s"warp $warpId thread $threadId active status error, hardware: ${hwThreadActive}, simulator: ${swThreadActive}")
                  simFailure(s"warp $warpId thread $threadId active status error, hardware: ${hwThreadActive}, simulator: ${swThreadActive}")
                }
              }
            }
            this.logger.info("check schedule status pass")
          }

        }


        busyMonitor.join()

        scribe.Logger.resetRoot()
      }
    }
  }
}


class CoreBinTestbench(hwGen: =>YavgCore, sim: CoreSimulator ) extends CoreBasicTestbench(hwGen, sim) with BinTestbench

class CoreSingleInstrTestbench(hwGen: =>YavgCore, sim: CoreSimulator) extends CoreBasicTestbench(hwGen, sim) with SingleInstrTestbench

