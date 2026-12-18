package yavg.test.runner

import scribe.AnyLogging
import spinal.core.ClockDomain
import spinal.core.sim._
import spinal.lib.bus.bmb.Bmb
import yavg.emu.ctx.mem.MemPlugin

import java.util.concurrent.LinkedBlockingQueue

/** Software-backed single-beat BMB responder for CoreTarget and SocketTarget simulations. */
object BmbSimResponder extends AnyLogging {
  def attach(bus: Bmb, cd: ClockDomain, mem: MemPlugin): Unit = {
    val p = bus.p.access
    val dataByte = p.byteCount
    val hasSource = p.sourceWidth > 0
    val hasContext = p.contextWidth > 0
    val fullMask = (BigInt(1) << dataByte) - 1
    val rspQueue = new LinkedBlockingQueue[(BigInt, BigInt, BigInt)]()

    fork {
      bus.cmd.ready #= true
      while (true) {
        cd.waitSamplingWhere(bus.cmd.valid.toBoolean && bus.cmd.ready.toBoolean)
        assert(bus.cmd.last.toBoolean, "BmbSimResponder only supports single-beat BMB commands")
        if (p.lengthWidth > 0) {
          assert(bus.cmd.length.toInt < dataByte, "BmbSimResponder only supports single-beat BMB lengths")
        }
        val addr = bus.cmd.address.toLong
        assert((addr & (dataByte - 1)) == 0, s"BmbSimResponder requires word-aligned address (got 0x${addr.toHexString})")
        val source = if (hasSource) bus.cmd.source.toBigInt else BigInt(0)
        val context = if (hasContext) bus.cmd.context.toBigInt else BigInt(0)
        val isWrite = bus.cmd.opcode.toInt == Bmb.Cmd.Opcode.WRITE
        assert(if (isWrite) p.canWrite else p.canRead, s"BmbSimResponder received illegal opcode (isWrite=$isWrite)")
        if (isWrite) {
          val data = bus.cmd.data.toBigInt
          val mask = if (p.canMask) bus.cmd.mask.toBigInt else fullMask
          logger.trace(s"recv bmb write: addr=0x${addr.toHexString}, src=$source, mask=0b${mask.toString(2)}, data=0x${data.toString(16)}")
          mem.write(addr, dataByte, data, strb = mask)
          rspQueue.put((BigInt(0), source, context))
        } else {
          val rspData = mem.read(addr, dataByte)
          logger.trace(s"recv bmb read: addr=0x${addr.toHexString}, src=$source, data=0x${rspData.toString(16)}")
          rspQueue.put((rspData, source, context))
        }
      }
    }

    fork {
      bus.rsp.valid #= false
      while (true) {
        if (rspQueue.size > 0) {
          val (rspData, source, context) = rspQueue.poll()
          bus.rsp.valid #= true
          bus.rsp.last #= true
          bus.rsp.opcode #= Bmb.Rsp.Opcode.SUCCESS
          if (p.canRead) bus.rsp.data #= rspData
          if (hasSource) bus.rsp.source #= source
          if (hasContext) bus.rsp.context #= context
          cd.waitSamplingWhere(bus.rsp.ready.toBoolean)
          bus.rsp.valid #= false
        } else {
          cd.waitSampling()
        }
      }
    }
  }
}
