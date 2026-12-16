package yavg.test.runner

import scribe.AnyLogging
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.YavgSocket
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

import java.util.concurrent.LinkedBlockingQueue

/** Simulation target for YavgSocket with a software-backed unified memory responder. */
object SocketTarget extends AnyLogging with SimTarget[YavgSocket] {
  override def coresOf(dut: YavgSocket): Seq[YavgCore] = dut.cores
  override def clockPeriod: Long = 10L

  override def open(dut: YavgSocket): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin()

    override def reset(): Unit = {
      dut.io.baseDcrs.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)

      val memIf = dut.io.mem
      val dataByte = memIf.req.data.getBitsWidth / 8
      val reqQueue = new LinkedBlockingQueue[(BigInt, BigInt)]()

      fork {
        memIf.req.ready #= true
        while (true) {
          cd.waitSamplingWhere(memIf.req.valid.toBoolean && memIf.req.ready.toBoolean)
          val addr = memIf.req.address.toLong
          val tag = memIf.req.tag.toBigInt
          val write = memIf.req.write.toBoolean
          val data = memIf.req.data.toBigInt
          val strb = memIf.req.mask.toBigInt
          logger.trace(s"recv req: addr=$addr, tag=$tag, write=$write, mask=0b${strb.toString(2)}, data=0x${data.toString(16)}")
          if (write) {
            mem.write(addr, dataByte, data, strb = strb)
            if (memIf.config.withWriteRsp) {
              reqQueue.put((BigInt(0), tag))
            }
          } else {
            val rspData = mem.read(addr, dataByte)
            reqQueue.put((rspData, tag))
          }
        }
      }

      fork {
        memIf.rsp.valid #= false
        while (true) {
          if (reqQueue.size > 0) {
            val (rspData, tag) = reqQueue.poll()
            logger.trace(s"send rsp: tag=$tag, data=0x${rspData.toString(16)}")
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

    override def start(startupPC: Long): Unit = {
      cd.waitSampling(10)
      dut.io.baseDcrs.valid #= true
      dut.io.baseDcrs.startupPC #= startupPC
      cd.waitSamplingWhere(dut.io.baseDcrs.ready.toBoolean)
      dut.io.baseDcrs.valid #= false
    }
  }
}
