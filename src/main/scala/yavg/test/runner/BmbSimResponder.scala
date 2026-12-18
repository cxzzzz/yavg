package yavg.test.runner

import scribe.AnyLogging
import spinal.core.ClockDomain
import spinal.core.sim._
import spinal.lib.bus.bmb.Bmb
import yavg.emu.ctx.mem.MemPlugin

import java.util.concurrent.LinkedBlockingQueue

/** Standard software-backed BMB slave VIP supporting single/multi-beat reads and writes. */
object BmbSimResponder extends AnyLogging {
  trait Timing {
    def nextCmdReady(): Boolean
    def nextResponseDelay(): Int
    def nextInterBeatDelay(): Int
  }

  object Timing {
    def Ideal: Timing = Fixed()

    case class Fixed(
        responseDelay: Int = 0,
        interBeatDelay: Int = 0,
        cmdInterval: Int = 1
    ) extends Timing {
      require(responseDelay >= 0 && interBeatDelay >= 0 && cmdInterval >= 1)
      private var cmdTick = 0
      override def nextCmdReady(): Boolean = {
        val ready = cmdTick == 0
        cmdTick = (cmdTick + 1) % cmdInterval
        ready
      }
      override def nextResponseDelay(): Int = responseDelay
      override def nextInterBeatDelay(): Int = interBeatDelay
    }

    case class Random(
        responseDelay: Range.Inclusive = 1 to 5,
        interBeatDelay: Range.Inclusive = 0 to 2,
        cmdReadyProb: Double = 2.0 / 3.0,
        seed: Int = 42
    ) extends Timing {
      require(responseDelay.nonEmpty && responseDelay.start >= 0)
      require(interBeatDelay.nonEmpty && interBeatDelay.start >= 0)
      require(cmdReadyProb > 0.0 && cmdReadyProb <= 1.0)
      private val rng = new scala.util.Random(seed)
      override def nextCmdReady(): Boolean = rng.nextDouble() < cmdReadyProb
      override def nextResponseDelay(): Int = responseDelay(rng.nextInt(responseDelay.length))
      override def nextInterBeatDelay(): Int = interBeatDelay(rng.nextInt(interBeatDelay.length))
    }
  }

  class Handle(var timing: Timing = Timing.Ideal) {
    var cmdCount: Int = 0
    var lastCmdLength: Int = 0
  }

  private case class RspBeat(readyCycle: Long, data: BigInt, source: BigInt, context: BigInt, last: Boolean)

  def attach(bus: Bmb, cd: ClockDomain, mem: MemPlugin): Handle =
    attach(
      bus = bus,
      cd = cd,
      readBeat = (addr, bytes) => mem.read(addr, bytes),
      writeBeat = (addr, bytes, data, mask) => mem.write(addr, bytes, data, strb = mask)
    )

  def attach(
      bus: Bmb,
      cd: ClockDomain,
      readBeat: (Long, Int) => BigInt,
      writeBeat: (Long, Int, BigInt, BigInt) => Unit = (_, _, _, _) =>
        throw new UnsupportedOperationException("BmbSimResponder received WRITE on read-only backing store"),
      timing: Timing = Timing.Ideal
  ): Handle = {
    val p = bus.p.access
    val dataByte = p.byteCount
    val hasSource = p.sourceWidth > 0
    val hasContext = p.contextWidth > 0
    val fullMask = (BigInt(1) << dataByte) - 1
    val handle = new Handle(timing = timing)
    val rspQueue = new LinkedBlockingQueue[RspBeat]()
    @volatile var cycle = 0L

    fork {
      var writeBeatIdx = 0
      var writeBaseAddr = 0L
      var writeExpectedBeats = 0
      var writeLength = 0
      var writeSource = BigInt(0)
      var writeContext = BigInt(0)

      bus.cmd.ready #= true
      while (true) {
        bus.cmd.ready #= handle.timing.nextCmdReady()
        cd.waitSampling()
        cycle += 1
        if (bus.cmd.valid.toBoolean && bus.cmd.ready.toBoolean) {
          val isWrite = bus.cmd.opcode.toInt == Bmb.Cmd.Opcode.WRITE
          val isLast = bus.cmd.last.toBoolean
          assert(if (isWrite) p.canWrite else p.canRead, s"BmbSimResponder received illegal opcode (isWrite=$isWrite)")

          if (isWrite) {
            if (writeBeatIdx == 0) {
              val addr = bus.cmd.address.toLong
              val length = if (p.lengthWidth > 0) bus.cmd.length.toInt else dataByte - 1
              assert(
                ((addr & (Bmb.boundarySize - 1)) + length) < Bmb.boundarySize,
                s"BmbSimResponder write burst crosses ${Bmb.boundarySize}B BMB boundary (addr=0x${addr.toHexString}, length=$length)"
              )
              val startByte = (addr & (dataByte - 1)).toInt
              writeBaseAddr = addr & ~(dataByte.toLong - 1)
              writeExpectedBeats = (startByte + length) / dataByte + 1
              writeLength = length
              writeSource = if (hasSource) bus.cmd.source.toBigInt else BigInt(0)
              writeContext = if (hasContext) bus.cmd.context.toBigInt else BigInt(0)
            }
            val beatAddr = writeBaseAddr + writeBeatIdx.toLong * dataByte
            val data = bus.cmd.data.toBigInt
            val mask = if (p.canMask) bus.cmd.mask.toBigInt else fullMask
            logger.trace(s"recv bmb write beat $writeBeatIdx: addr=0x${beatAddr.toHexString}, src=$writeSource, mask=0b${mask.toString(2)}, data=0x${data.toString(16)}")
            writeBeat(beatAddr, dataByte, data, mask)
            writeBeatIdx += 1
            if (isLast) {
              assert(
                writeBeatIdx == writeExpectedBeats,
                s"BmbSimResponder write burst beat mismatch: got $writeBeatIdx, expected $writeExpectedBeats (length=$writeLength)"
              )
              handle.cmdCount += 1
              handle.lastCmdLength = writeLength
              rspQueue.put(RspBeat(cycle + handle.timing.nextResponseDelay(), BigInt(0), writeSource, writeContext, last = true))
              writeBeatIdx = 0
            }
          } else {
            assert(writeBeatIdx == 0, "BmbSimResponder received READ during an unfinished WRITE burst")
            assert(isLast, "BmbSimResponder requires last=true on BMB READ commands")
            val addr = bus.cmd.address.toLong
            val length = if (p.lengthWidth > 0) bus.cmd.length.toInt else dataByte - 1
            assert(
              ((addr & (Bmb.boundarySize - 1)) + length) < Bmb.boundarySize,
              s"BmbSimResponder read burst crosses ${Bmb.boundarySize}B BMB boundary (addr=0x${addr.toHexString}, length=$length)"
            )
            val startByte = (addr & (dataByte - 1)).toInt
            val baseBeatAddr = addr & ~(dataByte.toLong - 1)
            val beats = (startByte + length) / dataByte + 1
            val source = if (hasSource) bus.cmd.source.toBigInt else BigInt(0)
            val context = if (hasContext) bus.cmd.context.toBigInt else BigInt(0)
            handle.cmdCount += 1
            handle.lastCmdLength = length
            val readyCycle = cycle + handle.timing.nextResponseDelay()
            logger.trace(s"recv bmb read: addr=0x${addr.toHexString}, src=$source, beats=$beats")
            for (b <- 0 until beats) {
              val beatAddr = baseBeatAddr + b.toLong * dataByte
              val rspData = readBeat(beatAddr, dataByte)
              rspQueue.put(RspBeat(readyCycle, rspData, source, context, last = (b == beats - 1)))
            }
          }
        }
      }
    }

    fork {
      bus.rsp.valid #= false
      while (true) {
        val beat = rspQueue.peek()
        if (beat != null && beat.readyCycle <= cycle) {
          rspQueue.poll()
          bus.rsp.valid #= true
          bus.rsp.last #= beat.last
          bus.rsp.opcode #= Bmb.Rsp.Opcode.SUCCESS
          if (p.canRead) bus.rsp.data #= beat.data
          if (hasSource) bus.rsp.source #= beat.source
          if (hasContext) bus.rsp.context #= beat.context
          cd.waitSamplingWhere(bus.rsp.ready.toBoolean)
          bus.rsp.valid #= false
          if (!beat.last) {
            val bubble = handle.timing.nextInterBeatDelay()
            if (bubble > 0) cd.waitSampling(bubble)
          }
        } else {
          cd.waitSampling()
        }
      }
    }

    handle
  }
}
