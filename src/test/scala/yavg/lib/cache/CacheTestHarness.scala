package yavg.lib.cache

import scala.collection.mutable
import scala.util.Random

import org.scalatest.matchers.should.Matchers._
import spinal.core.{ClockDomain, log2Up}
import spinal.core.sim._
import spinal.lib.Event
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}

import yavg.test.runner.BmbSimResponder

/** Shared black-box BMB test harness for ReadOnlyCache and ReadWriteCache. */
object CacheTestHarness {

  case class Req(
      isWrite: Boolean,
      addr: Int,
      data: BigInt = BigInt(0),
      mask: BigInt = BigInt(0),
      source: Int = -1, // < 0 auto-allocates an idle BMB source
      ctx: Int = 0
  )

  private case class ExpectedRsp(isWrite: Boolean, data: BigInt, ctx: Int, seq: Int)

  def makeCpuParam(
      dataWidth: Int,
      canWrite: Boolean,
      addrWidth: Int = 16,
      sourceCount: Int = 8,
      contextWidth: Int = 4,
      canMask: Boolean = true
  ): BmbParameter =
    BmbAccessParameter(addressWidth = addrWidth, dataWidth = dataWidth)
      .addSources(
        sourceCount,
        BmbSourceParameter(
          contextWidth = contextWidth,
          lengthWidth = log2Up(dataWidth / 8),
          alignment = if (canWrite) BmbParameter.BurstAlignement.LENGTH else BmbParameter.BurstAlignement.WORD,
          canRead = true,
          canWrite = canWrite,
          canMask = canWrite && canMask,
          maximumPendingTransaction = 1
        )
      )
      .toBmbParameter()

  class ByteMem {
    private val bytes = mutable.Map[Int, Int]()

    private def defaultByte(addr: Int): Int =
      ((addr * 37) ^ (addr >> 3) ^ 0x5a) & 0xff

    def readByte(addr: Int): Int = bytes.getOrElse(addr, defaultByte(addr))

    def readBeat(baseAddr: Int, beatBytes: Int): BigInt = {
      var acc = BigInt(0)
      for (b <- 0 until beatBytes) acc |= (BigInt(readByte(baseAddr + b)) << (b * 8))
      acc
    }

    def writeBeat(baseAddr: Int, beatBytes: Int, data: BigInt, mask: BigInt): Unit = {
      for (b <- 0 until beatBytes) {
        if (mask.testBit(b)) bytes(baseAddr + b) = ((data >> (b * 8)) & 0xff).toInt
      }
    }

    def snapshotKeys: Set[Int] = bytes.keySet.toSet
  }

  class MemStats {
    var readCmds: Int = 0
    var writeCmds: Int = 0
    var writeRsps: Int = 0
    var rawViolation: Option[String] = None
    var stabilityViolation: Option[String] = None
    private val inflightWriteLines = mutable.Map[Long, Int]()
    private val inflightWriteQueue = mutable.Queue[Long]()

    def onCmd(isWrite: Boolean, addr: Long, lineBytes: Int): Unit = {
      val lineAddr = addr & ~(lineBytes.toLong - 1)
      if (isWrite) {
        writeCmds += 1
        inflightWriteLines(lineAddr) = inflightWriteLines.getOrElse(lineAddr, 0) + 1
        inflightWriteQueue.enqueue(lineAddr)
      } else {
        readCmds += 1
        if (inflightWriteLines.getOrElse(lineAddr, 0) > 0 && rawViolation.isEmpty) {
          rawViolation = Some(f"RAW violation: mem READ 0x$addr%x while write to line 0x$lineAddr%x is unacknowledged")
        }
      }
    }

    def onRsp(isWrite: Boolean): Unit = {
      if (isWrite) {
        writeRsps += 1
        val lineAddr = inflightWriteQueue.dequeue()
        val cnt = inflightWriteLines(lineAddr) - 1
        if (cnt == 0) inflightWriteLines.remove(lineAddr) else inflightWriteLines(lineAddr) = cnt
      }
    }
  }

  def attachBmbMonitors(
      cpu: Bmb,
      mem: Bmb,
      lineBytes: Int,
      cd: ClockDomain,
      backingMem: ByteMem,
      stats: MemStats,
      timing: BmbSimResponder.Timing = BmbSimResponder.Timing.Ideal
  ): BmbSimResponder.Handle = {
    val handle = BmbSimResponder.attach(
      bus = mem,
      cd = cd,
      readBeat = (addr, bytes) => backingMem.readBeat(addr.toInt, bytes),
      writeBeat = (addr, bytes, data, mask) => backingMem.writeBeat(addr.toInt, bytes, data, mask),
      timing = timing
    )

    // Monitors io.mem RAW/counts and valid && !ready payload stability on io.mem.cmd and io.cpu.rsp.
    fork {
      val cmdIsWriteQueue = mutable.Queue[Boolean]()
      var prevMemCmd: Option[(Int, Long, Int, BigInt, BigInt, Int, Boolean)] = None
      var prevCpuRsp: Option[(Int, BigInt, Int, Int, Boolean)] = None
      val memHasCtx = mem.p.access.contextWidth > 0
      val cpuHasSrc = cpu.p.access.sourceWidth > 0
      val cpuHasCtx = cpu.p.access.contextWidth > 0

      while (true) {
        cd.waitSampling()

        if (mem.cmd.valid.toBoolean) {
          val cur = (
            if (mem.p.access.canWrite) mem.cmd.opcode.toInt else Bmb.Cmd.Opcode.READ,
            mem.cmd.address.toLong,
            if (mem.p.access.lengthWidth > 0) mem.cmd.length.toInt else 0,
            if (mem.p.access.canWrite) mem.cmd.data.toBigInt else BigInt(0),
            if (mem.p.access.canMask) mem.cmd.mask.toBigInt else BigInt(0),
            if (memHasCtx) mem.cmd.context.toInt else 0,
            mem.cmd.last.toBoolean
          )
          prevMemCmd.foreach { prev =>
            if (prev != cur && stats.stabilityViolation.isEmpty) {
              stats.stabilityViolation = Some(s"io.mem.cmd mutated while stalled: $prev -> $cur")
            }
          }
          prevMemCmd = if (mem.cmd.ready.toBoolean) None else Some(cur)
        } else {
          if (prevMemCmd.isDefined && stats.stabilityViolation.isEmpty) {
            stats.stabilityViolation = Some("io.mem.cmd valid dropped while !ready")
          }
          prevMemCmd = None
        }

        if (cpu.rsp.valid.toBoolean) {
          val cur = (
            cpu.rsp.opcode.toInt,
            cpu.rsp.data.toBigInt,
            if (cpuHasSrc) cpu.rsp.source.toInt else 0,
            if (cpuHasCtx) cpu.rsp.context.toInt else 0,
            cpu.rsp.last.toBoolean
          )
          prevCpuRsp.foreach { prev =>
            if (prev != cur && stats.stabilityViolation.isEmpty) {
              stats.stabilityViolation = Some(s"io.cpu.rsp mutated while stalled: $prev -> $cur")
            }
          }
          prevCpuRsp = if (cpu.rsp.ready.toBoolean) None else Some(cur)
        } else {
          if (prevCpuRsp.isDefined && stats.stabilityViolation.isEmpty) {
            stats.stabilityViolation = Some("io.cpu.rsp valid dropped while !ready")
          }
          prevCpuRsp = None
        }

        if (mem.cmd.valid.toBoolean && mem.cmd.ready.toBoolean && mem.cmd.last.toBoolean) {
          val isWrite = mem.p.access.canWrite && mem.cmd.opcode.toInt == Bmb.Cmd.Opcode.WRITE
          stats.onCmd(isWrite, mem.cmd.address.toLong, lineBytes)
          cmdIsWriteQueue.enqueue(isWrite)
        }
        if (mem.rsp.valid.toBoolean && mem.rsp.ready.toBoolean && mem.rsp.last.toBoolean) {
          stats.onRsp(cmdIsWriteQueue.dequeue())
        }
      }
    }

    handle
  }

  def driveCpuCmd(cpu: Bmb, req: Req, src: Int): Unit = {
    val beatBytes = cpu.p.access.byteCount
    cpu.cmd.valid #= true
    cpu.cmd.last #= true
    if (cpu.p.access.canWrite) {
      cpu.cmd.opcode #= (if (req.isWrite) Bmb.Cmd.Opcode.WRITE else Bmb.Cmd.Opcode.READ)
      cpu.cmd.data #= req.data
    } else {
      cpu.cmd.opcode #= Bmb.Cmd.Opcode.READ
    }
    cpu.cmd.address #= req.addr
    if (cpu.p.access.lengthWidth > 0) cpu.cmd.length #= (beatBytes - 1)
    if (cpu.p.access.canMask) cpu.cmd.mask #= req.mask
    if (cpu.p.access.sourceWidth > 0) cpu.cmd.source #= src
    if (cpu.p.access.contextWidth > 0) cpu.cmd.context #= req.ctx
  }

  def initInputs(cpu: Bmb, inv: Event): Unit = {
    driveCpuCmd(cpu, Req(isWrite = false, addr = 0), src = 0)
    cpu.cmd.valid #= false
    cpu.rsp.ready #= true
    inv.valid #= false
  }

  def doInvalidate(inv: Event, cd: ClockDomain): Unit = {
    inv.valid #= true
    cd.waitSamplingWhere(inv.ready.toBoolean)
    inv.valid #= false
  }

  def waitWritesDrained(cd: ClockDomain, stats: MemStats, expectedWriteRsps: Int, maxCycles: Int = 800): Unit = {
    var waited = 0
    while (stats.writeRsps < expectedWriteRsps) {
      assert(waited < maxCycles, s"Write responses stalled at ${stats.writeRsps}/$expectedWriteRsps")
      cd.waitSampling()
      waited += 1
    }
  }

  def issueSingle(cpu: Bmb, cd: ClockDomain, req: Req): (BigInt, Int, Int) = {
    val src = if (req.source >= 0) req.source else 0
    driveCpuCmd(cpu, req, src)
    cd.waitSamplingWhere(cpu.cmd.ready.toBoolean)
    cpu.cmd.valid #= false
    cd.waitSamplingWhere(cpu.rsp.valid.toBoolean && cpu.rsp.ready.toBoolean)
    assert(cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && cpu.rsp.last.toBoolean)
    val gotSrc = if (cpu.p.access.sourceWidth > 0) cpu.rsp.source.toInt else 0
    val gotCtx = if (cpu.p.access.contextWidth > 0) cpu.rsp.context.toInt else 0
    (cpu.rsp.data.toBigInt, gotSrc, gotCtx)
  }

  /** Multi-source OOO BMB stream driver enforcing <= 1 in-flight transaction per source. */
  def runStream(
      cpu: Bmb,
      cd: ClockDomain,
      reqs: Seq[Req],
      golden: ByteMem,
      randomRspStall: Boolean = false,
      seed: Int = 17
  ): Unit = {
    val beatBytes = cpu.p.access.byteCount
    val fullMask = (BigInt(1) << beatBytes) - 1
    val sourceCount = 1 << cpu.p.access.sourceWidth
    val hasSrc = cpu.p.access.sourceWidth > 0
    val hasCtx = cpu.p.access.contextWidth > 0
    val rng = new Random(seed)
    val inflight = mutable.Map[Int, ExpectedRsp]()

    val rspThread = fork {
      var received = 0
      while (received < reqs.size) {
        cpu.rsp.ready #= (if (randomRspStall) rng.nextInt(3) != 0 else true)
        cd.waitSampling()
        if (cpu.rsp.valid.toBoolean && cpu.rsp.ready.toBoolean) {
          val gotSrc = if (hasSrc) cpu.rsp.source.toInt else 0
          val gotCtx = if (hasCtx) cpu.rsp.context.toInt else 0
          val gotData = cpu.rsp.data.toBigInt
          assert(cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && cpu.rsp.last.toBoolean)
          val exp = inflight
            .remove(gotSrc)
            .getOrElse(throw new AssertionError(s"Unexpected response for idle source $gotSrc"))
          assert(
            gotCtx == exp.ctx && (exp.isWrite || gotData == exp.data),
            f"Mismatch seq=${exp.seq} (write=${exp.isWrite}, src=$gotSrc): got (0x$gotData%x, ctx=$gotCtx), exp (0x${exp.data}%x, ctx=${exp.ctx})"
          )
          received += 1
        }
      }
      cpu.rsp.ready #= true
    }

    var nextAutoSrc = 0
    for ((req, idx) <- reqs.zipWithIndex) {
      val src =
        if (!hasSrc) {
          while (inflight.nonEmpty) { cpu.cmd.valid #= false; cd.waitSampling() }
          0
        } else if (req.source >= 0) {
          while (inflight.contains(req.source)) { cpu.cmd.valid #= false; cd.waitSampling() }
          req.source
        } else {
          while (inflight.size >= sourceCount) { cpu.cmd.valid #= false; cd.waitSampling() }
          while (inflight.contains(nextAutoSrc)) nextAutoSrc = (nextAutoSrc + 1) % sourceCount
          val chosen = nextAutoSrc
          nextAutoSrc = (nextAutoSrc + 1) % sourceCount
          chosen
        }

      val effMask = if (cpu.p.access.canMask) req.mask else fullMask
      val expData =
        if (req.isWrite) {
          golden.writeBeat(req.addr, beatBytes, req.data, effMask)
          BigInt(0)
        } else {
          golden.readBeat(req.addr, beatBytes)
        }
      inflight(src) = ExpectedRsp(req.isWrite, expData, if (hasCtx) req.ctx else 0, idx)
      driveCpuCmd(cpu, req, src)
      cd.waitSamplingWhere(cpu.cmd.ready.toBoolean)
    }
    cpu.cmd.valid #= false
    rspThread.join()
  }

  /** Sweeps secondary miss arrival across refill beats including exact last-beat completion. */
  def sweepSecondaryMissTail(
      cpu: Bmb,
      inv: Event,
      cd: ClockDomain,
      stats: MemStats,
      golden: ByteMem,
      addr: Int,
      maxDelay: Int
  ): Unit = {
    val beatBytes = cpu.p.access.byteCount
    val exp = golden.readBeat(addr, beatBytes)
    for (secDelay <- 0 to maxDelay) {
      doInvalidate(inv, cd)
      val readsBefore = stats.readCmds
      val got = mutable.Map[Int, BigInt]()
      val watch = fork {
        while (got.size < 2) {
          cd.waitSampling()
          if (cpu.rsp.valid.toBoolean && cpu.rsp.ready.toBoolean) {
            got(cpu.rsp.source.toInt) = cpu.rsp.data.toBigInt
          }
        }
      }
      driveCpuCmd(cpu, Req(isWrite = false, addr = addr, ctx = 1), src = 0)
      cd.waitSamplingWhere(cpu.cmd.ready.toBoolean)
      cpu.cmd.valid #= false
      if (secDelay > 0) cd.waitSampling(secDelay)
      driveCpuCmd(cpu, Req(isWrite = false, addr = addr, ctx = 2), src = 1)
      cd.waitSamplingWhere(cpu.cmd.ready.toBoolean)
      cpu.cmd.valid #= false
      watch.join()
      got(0) shouldBe exp
      got(1) shouldBe exp
      stats.readCmds shouldBe (readsBefore + 1)
    }
  }
}
