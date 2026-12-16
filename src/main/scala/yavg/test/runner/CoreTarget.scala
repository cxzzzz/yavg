package yavg.test.runner

import scribe.AnyLogging
import spinal.core.assert
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.loadstore.LoadStoreService
import yavg.rtl.core.fetch.FetchService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases.Program

import java.util.concurrent.LinkedBlockingQueue

/** Simulation target for a standalone YavgCore with software-backed I/D memory responders. */
object CoreTarget extends AnyLogging with SimTarget[YavgCore] {
  override def coresOf(dut: YavgCore): Seq[YavgCore] = Seq(dut)
  override def clockPeriod: Long = 10L

  override def open(dut: YavgCore): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin()

    override def reset(): Unit = {
      dut.host[ScheduleService].baseDcrsIf.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)

      // Instruction cache memory responder
      val iCacheIf = dut[FetchService].memIf
      val iReqQueue = new LinkedBlockingQueue[(Long, BigInt)]()
      fork {
        iCacheIf.req.ready #= true
        while (true) {
          cd.waitSamplingWhere(iCacheIf.req.valid.toBoolean && iCacheIf.req.ready.toBoolean)
          iReqQueue.put((iCacheIf.req.address.toLong, iCacheIf.req.tag.wid.toBigInt))
        }
      }
      fork {
        iCacheIf.rsp.valid #= false
        while (true) {
          if (iReqQueue.size > 0) {
            val (addr, wid) = iReqQueue.poll()
            iCacheIf.rsp.valid #= true
            iCacheIf.rsp.data #= mem.read(addr, byte = 4)
            iCacheIf.rsp.tag.wid #= wid
            cd.waitSamplingWhere(iCacheIf.rsp.ready.toBoolean)
            iCacheIf.rsp.valid #= false
          } else {
            cd.waitSampling()
          }
        }
      }

      // Data cache memory responders
      val memIf = dut[LoadStoreService].memIf
      val dataByte = memIf(0).req.data.getBitsWidth / 8
      for (i <- memIf.indices) {
        val dReqQueue = new LinkedBlockingQueue[(BigInt, BigInt)]()
        fork {
          memIf(i).req.ready #= true
          while (true) {
            cd.waitSamplingWhere(memIf(i).req.valid.toBoolean && memIf(i).req.ready.toBoolean)
            val addr = memIf(i).req.address.toLong
            val tag = memIf(i).req.tag.toBigInt
            val write = memIf(i).req.write.toBoolean
            val data = memIf(i).req.data.toBigInt
            val strb = memIf(i).req.mask.toBigInt
            logger.trace(s"recv req: addr=$addr, tag=$tag, write=$write, mask=0b${strb.toString(2)}, data=0x${data.toString(16)}")
            if (write) {
              mem.write(addr, dataByte, data, strb = strb)
              if (memIf(i).config.withWriteRsp) {
                dReqQueue.put((BigInt(0), tag))
              }
            } else {
              val rspData = mem.read(addr, dataByte)
              dReqQueue.put((rspData, tag))
            }
          }
        }
        fork {
          memIf(i).rsp.valid #= false
          while (true) {
            if (dReqQueue.size > 0) {
              val (rspData, tag) = dReqQueue.poll()
              logger.trace(s"send rsp: tag=$tag, data=0x${rspData.toString(16)}")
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
      }
    }

    override def start(startupPC: Long): Unit = {
      val baseDcrs = dut.host[ScheduleService].baseDcrsIf
      cd.waitSampling(10)
      baseDcrs.valid #= true
      baseDcrs.startupPC #= startupPC
      cd.waitSamplingWhere(baseDcrs.ready.toBoolean)
      baseDcrs.valid #= false
    }
  }
}
