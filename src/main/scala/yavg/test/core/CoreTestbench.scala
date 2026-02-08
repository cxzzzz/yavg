package yavg.test.core

import scribe.{LogRecord, Priority}
import spinal.core.sim._
import yavg.YavgCoreParam
import yavg.rtl.core._
import yavg.isa.Yavg.{ADD, ADDI, JAL, JOIN, ORI, SPLIT, SUB, TMC, WSPAWN, XORI}
import scribe.message.LoggableMessage
import scribe.modify.LogModifier
import scribe._
import scribe.writer.ConsoleWriter
import spinal.core.{Bits, assert}
import spinal.core.fiber.Fiber
import spinal.sim.SimManagerContext
import yavg.ctx.{Context, DCachePlugin, ICachePlugin}
import yavg.ctx
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.{FetchPlugin, FetchService}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.misc.BusyService
import yavg.sim.CoreSimulator
import yavg.trace.{HardTrace, Trace, TraceEvent}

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


class CoreTestbench(hwGen: => YavgCore, sim:CoreSimulator) {
  val cp = sim.ctx.host[YavgCoreParam]
  val iCache = new ICachePlugin(cp.instrWidth)
  val dCache = new DCachePlugin()

  val compiledHw = SpinalSimConfig().withVcdWave.compile{
    val hw = hwGen
    Fiber.patch {
      hw.host[RegfileService].getRegfileValue.simPublic()
      hw.host[ScheduleService].getWarpStatusIf.simPublic()
    }
    hw
  }

  private var startupPC = 0L
  def withStartupPC(pc:Long):this.type = {
    this.startupPC = pc
    this
  }

  private var defaultInstr: Option[Instruction] = None
  private var instrs: Map[Long, Seq[Instruction]] = Map()
  def withInstrs(instrs:Map[Long,Seq[Instruction]], default: Instruction = null) = {
    this.instrs = instrs
    this.defaultInstr = Option(default)
    this
  }

  private var initData: Map[Long, Array[Byte]] = Map()
  def withInitData(data: Map[Long, Array[Byte]]) = {
    this.initData = data
    this
  }

  def doSim(timeout: Long = 0, name: String = "test"): Unit = {

    compiledHw.doSim(name) {
      //golden.ctx.schedule.setupCheck(core.host[ScheduleService])
      //golden.ctx.regfile.setupCheck(core.host[RegfileService])
      dut => {
        sim.reset()
        iCache.reset()
        dCache.reset()

        val simICache = sim.ctx.host[ICachePlugin]
        if (defaultInstr.nonEmpty) {
          iCache.setDefaultInstr(defaultInstr.get)
          simICache.setDefaultInstr(defaultInstr.get)
        }
        instrs.foreach(instr => iCache.addInstrs(instr._2, instr._1))
        instrs.foreach(instr => simICache.addInstrs(instr._2, instr._1))

        val simDCache = sim.ctx.host[DCachePlugin]
        for((addr, data) <- initData){
          dCache.write(addr, data)
          simDCache.write(addr, data)
        }

        sim.run(startupPC)

        scribe.Logger.root.withModifier(SimLoggerModifier).replace()
        val cd = dut.clockDomain

        if (timeout > 0) SimTimeout(timeout)
        dut.clockDomain.forkStimulus(10)
        dut.host[ScheduleService].getBaseDcrsIf.startupPC #= startupPC
        dut.host.list[HardTrace[_]].foreach(_.record())

        val iCacheMonitor = {
          val iCacheIf = dut[FetchService].getICacheIf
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
                val rspData = iCache.getInstr(addr)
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
          val memIf = dut[LoadStoreService[_]].memIf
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
                  dCache.write(addr, dataByte, data, strb = strb)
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
                  val rspData = dCache.read(addr, dataByte)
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

object CoreTestbench extends App {
  val cp = YavgCoreParam()
  val tb = new CoreTestbench(YavgCore.default(cp), new CoreSimulator(new YavgCoreContext(cp))).withStartupPC(0).withInstrs(
    //Map( 0L ->
    //  Seq(
    //    ADDI().RS1(0).IMM(1).RD(1),
    //    SUB().RS1(10).RS2(10).RD(5) ,
    //    TMC().RS1(5) )
    //)
    Map(0L -> Seq(
      ORI().RS1(0).RD(1).IMM(15),
      TMC().RS1(1),
      ORI().RS1(29).RD(3).IMM(2336),
      SPLIT().RS1(3).RS2(28),
      JAL().RD(0).IMM(6),
      XORI().RS1(0).RD(10).IMM(100),
      JAL().RD(0).IMM(4),
      ORI().RS1(0).RD(10).IMM(200),
      JOIN(),
      TMC().RS1(0)
    ))
  )

  tb.doSim()
}
