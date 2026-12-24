package yavg.lib.cache

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib.{master, slave}
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}
import yavg.rtl.lib.cache.{CacheParam, ReadWriteCache}
import yavg.test.runner.BmbSimResponder

import scala.collection.mutable
import scala.util.Random

class ReadWriteCacheCases extends AnyFlatSpec with Matchers {

  private case class Req(
      isWrite: Boolean,
      addr: Int,
      data: BigInt = BigInt(0),
      mask: BigInt = BigInt(0),
      source: Int = 0,
      ctx: Int = 0
  )

  private def makeCpuParam(
      dataWidth: Int,
      addrWidth: Int = 16,
      sourceCount: Int = 8,
      contextWidth: Int = 4
  ): BmbParameter =
    BmbAccessParameter(
      addressWidth = addrWidth,
      dataWidth = dataWidth
    ).addSources(
      sourceCount,
      BmbSourceParameter(
        contextWidth = contextWidth,
        lengthWidth = log2Up(dataWidth / 8),
        alignment = BmbParameter.BurstAlignement.LENGTH,
        canRead = true,
        canWrite = true,
        canMask = true
      )
    ).toBmbParameter()

  private class ByteMem {
    private val bytes = mutable.Map[Int, Int]()

    private def defaultByte(addr: Int): Int =
      ((addr * 37) ^ (addr >> 3) ^ 0x5a) & 0xff

    def readByte(addr: Int): Int = bytes.getOrElse(addr, defaultByte(addr))

    def readBeat(baseAddr: Int, beatBytes: Int): BigInt = {
      var acc = BigInt(0)
      for (b <- 0 until beatBytes) {
        acc |= (BigInt(readByte(baseAddr + b)) << (b * 8))
      }
      acc
    }

    def writeBeat(baseAddr: Int, beatBytes: Int, data: BigInt, mask: BigInt): Unit = {
      for (b <- 0 until beatBytes) {
        if (mask.testBit(b)) {
          bytes(baseAddr + b) = ((data >> (b * 8)) & 0xff).toInt
        }
      }
    }

    def snapshotKeys: Set[Int] = bytes.keySet.toSet
  }

  private class MemStats {
    var readCmds: Int = 0
    var writeCmds: Int = 0
    var writeRsps: Int = 0
    var rawViolation: Option[String] = None
    val inflightWriteLines = mutable.Map[Long, Int]()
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
          rawViolation = Some(f"RAW violation: mem READ to 0x$addr%x while write to line 0x$lineAddr%x is unacknowledged")
        }
      }
    }

    def onWriteRsp(): Unit = {
      writeRsps += 1
      val lineAddr = inflightWriteQueue.dequeue()
      val cnt = inflightWriteLines(lineAddr) - 1
      if (cnt == 0) inflightWriteLines.remove(lineAddr) else inflightWriteLines(lineAddr) = cnt
    }
  }

  private def attachMem(
      dut: ReadWriteCache,
      backingMem: ByteMem,
      stats: MemStats,
      timing: BmbSimResponder.Timing = BmbSimResponder.Timing.Ideal
  ): BmbSimResponder.Handle = {
    val lineBytes = dut.param.lineBytes
    val handle = BmbSimResponder.attach(
      bus = dut.io.mem,
      cd = dut.clockDomain,
      readBeat = (addr, bytes) => backingMem.readBeat(addr.toInt, bytes),
      writeBeat = (addr, bytes, data, mask) => backingMem.writeBeat(addr.toInt, bytes, data, mask),
      timing = timing
    )

    // Protocol monitor on io.mem: verifies write/read counts and strict RAW ordering on unacknowledged writes.
    fork {
      val cd = dut.clockDomain
      val cmdIsWriteQueue = mutable.Queue[Boolean]()
      while (true) {
        cd.waitSampling()
        if (dut.io.mem.cmd.valid.toBoolean && dut.io.mem.cmd.ready.toBoolean) {
          val isWrite = dut.io.mem.cmd.opcode.toInt == Bmb.Cmd.Opcode.WRITE
          val addr = dut.io.mem.cmd.address.toLong
          stats.onCmd(isWrite, addr, lineBytes)
          cmdIsWriteQueue.enqueue(isWrite)
        }
        if (dut.io.mem.rsp.valid.toBoolean && dut.io.mem.rsp.ready.toBoolean && dut.io.mem.rsp.last.toBoolean) {
          if (cmdIsWriteQueue.dequeue()) {
            stats.onWriteRsp()
          }
        }
      }
    }

    handle
  }

  private def driveCpuCmd(dut: ReadWriteCache, req: Req): Unit = {
    val beatBytes = dut.cpuParam.access.byteCount
    dut.io.cpu.cmd.valid #= true
    dut.io.cpu.cmd.last #= true
    dut.io.cpu.cmd.opcode #= (if (req.isWrite) Bmb.Cmd.Opcode.WRITE else Bmb.Cmd.Opcode.READ)
    dut.io.cpu.cmd.address #= req.addr
    dut.io.cpu.cmd.length #= (beatBytes - 1)
    dut.io.cpu.cmd.data #= req.data
    if (dut.cpuParam.access.canMask) dut.io.cpu.cmd.mask #= req.mask
    if (dut.cpuParam.access.sourceWidth > 0) dut.io.cpu.cmd.source #= req.source
    if (dut.cpuParam.access.contextWidth > 0) dut.io.cpu.cmd.context #= req.ctx
  }

  private def initInputs(dut: ReadWriteCache): Unit = {
    driveCpuCmd(dut, Req(isWrite = false, addr = 0))
    dut.io.cpu.cmd.valid #= false
    dut.io.cpu.rsp.ready #= true
    dut.io.invalidate #= false
  }

  private def pulseInvalidate(dut: ReadWriteCache): Unit = {
    dut.io.invalidate #= true
    dut.clockDomain.waitSampling()
    dut.io.invalidate #= false
  }

  private def waitWritesDrained(dut: ReadWriteCache, stats: MemStats, expectedWriteRsps: Int, maxCycles: Int = 500): Unit = {
    var waited = 0
    while (stats.writeRsps < expectedWriteRsps) {
      assert(
        waited < maxCycles,
        s"ReadWriteCache write responses stalled at ${stats.writeRsps}/$expectedWriteRsps after $maxCycles cycles"
      )
      dut.clockDomain.waitSampling()
      waited += 1
    }
  }

  private def issueSingle(dut: ReadWriteCache, req: Req): (BigInt, Int, Int) = {
    val cd = dut.clockDomain
    driveCpuCmd(dut, req)
    cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
    dut.io.cpu.cmd.valid #= false
    cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
    assert(dut.io.cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && dut.io.cpu.rsp.last.toBoolean)
    val gotSrc = if (dut.cpuParam.access.sourceWidth > 0) dut.io.cpu.rsp.source.toInt else 0
    val gotCtx = if (dut.cpuParam.access.contextWidth > 0) dut.io.cpu.rsp.context.toInt else 0
    (dut.io.cpu.rsp.data.toBigInt, gotSrc, gotCtx)
  }

  private def runStream(
      dut: ReadWriteCache,
      reqs: Seq[Req],
      golden: ByteMem,
      randomRspStall: Boolean = false,
      seed: Int = 17
  ): Int = {
    val cd = dut.clockDomain
    val beatBytes = dut.cpuParam.access.byteCount
    val hasSrc = dut.cpuParam.access.sourceWidth > 0
    val hasCtx = dut.cpuParam.access.contextWidth > 0
    val rng = new Random(seed)
    val expected = mutable.Queue[(Boolean, BigInt, Int, Int)]()
    var cycles = 0

    val rspThread = fork {
      var received = 0
      while (received < reqs.size) {
        dut.io.cpu.rsp.ready #= (if (randomRspStall) rng.nextInt(3) != 0 else true)
        cd.waitSampling()
        cycles += 1
        if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
          val (expIsWrite, expData, expSrc, expCtx) = expected.dequeue()
          val gotData = dut.io.cpu.rsp.data.toBigInt
          val gotSrc = if (hasSrc) dut.io.cpu.rsp.source.toInt else 0
          val gotCtx = if (hasCtx) dut.io.cpu.rsp.context.toInt else 0
          assert(
            dut.io.cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && dut.io.cpu.rsp.last.toBoolean,
            s"Bad BMB rsp status/last at rsp #$received"
          )
          assert(
            gotSrc == expSrc && gotCtx == expCtx && (expIsWrite || gotData == expData),
            f"Mismatch at rsp #$received (isWrite=$expIsWrite): got (0x$gotData%x, src=$gotSrc, ctx=$gotCtx), expected (0x$expData%x, src=$expSrc, ctx=$expCtx)"
          )
          received += 1
        }
      }
      dut.io.cpu.rsp.ready #= true
    }

    for (req <- reqs) {
      val expData =
        if (req.isWrite) {
          golden.writeBeat(req.addr, beatBytes, req.data, req.mask)
          BigInt(0)
        } else {
          golden.readBeat(req.addr, beatBytes)
        }
      expected.enqueue((req.isWrite, expData, if (hasSrc) req.source else 0, if (hasCtx) req.ctx else 0))
      driveCpuCmd(dut, req)
      cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
    }
    dut.io.cpu.cmd.valid #= false
    rspThread.join()
    cycles
  }

  private def verifyCacheConfig(
      param: CacheParam,
      cpuDataWidth: Int,
      writeQueueDepth: Int,
      simName: String
  ): Unit = {
    val cpuParam = makeCpuParam(dataWidth = cpuDataWidth)
    val beatBytes = cpuDataWidth / 8
    val beatsPerLine = param.lineBytes / beatBytes
    val setStride = param.sets * param.lineBytes
    val fullMask = (BigInt(1) << beatBytes) - 1

    SimConfig.compile(new ReadWriteCache(param, cpuParam, writeQueueDepth = writeQueueDepth)).doSim(simName) { dut =>
      dut.clockDomain.forkStimulus(10)
      initInputs(dut)
      val backing = new ByteMem
      val golden = new ByteMem
      val stats = new MemStats
      val resp = attachMem(dut, backing, stats)
      dut.clockDomain.waitSampling(2)

      var expectedWrites = 0

      // 1. Write Miss (WNA): must NOT allocate line, must update backing memory
      val wnaAddr = 0x0040
      val wnaVal = BigInt("1122334455667788" * (beatBytes / 8 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
      val halfMask = (BigInt(1) << (beatBytes / 2 max 1)) - 1
      golden.writeBeat(wnaAddr, beatBytes, wnaVal, halfMask)
      issueSingle(dut, Req(isWrite = true, addr = wnaAddr, data = wnaVal, mask = halfMask, source = 1, ctx = 3))
      expectedWrites += 1
      stats.readCmds shouldBe 0
      waitWritesDrained(dut, stats, expectedWrites)
      stats.writeCmds shouldBe expectedWrites
      backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

      // Subsequent Read to WNA line must miss (refill 1 line) and observe the written bytes
      val (r0, s0, c0) = issueSingle(dut, Req(isWrite = false, addr = wnaAddr, source = 2, ctx = 5))
      r0 shouldBe golden.readBeat(wnaAddr, beatBytes)
      s0 shouldBe 2
      c0 shouldBe 5
      stats.readCmds shouldBe 1

      // 2. Write Hit (partial byte mask & mask==0) -> immediate back-to-back Read Hit (zero extra mem reads)
      val hitWriteVal = (~wnaVal) & ((BigInt(1) << cpuDataWidth) - 1)
      val upperMask = fullMask ^ halfMask
      val hitSeq = Seq(
        Req(isWrite = true, addr = wnaAddr, data = hitWriteVal, mask = upperMask, source = 3, ctx = 1),
        Req(isWrite = true, addr = wnaAddr, data = BigInt(0), mask = BigInt(0), source = 3, ctx = 2),
        Req(isWrite = false, addr = wnaAddr, source = 3, ctx = 3),
        Req(isWrite = false, addr = wnaAddr + ((beatsPerLine - 1) * beatBytes), source = 3, ctx = 4)
      )
      runStream(dut, hitSeq, golden)
      expectedWrites += hitSeq.count(_.isWrite)
      stats.readCmds shouldBe 1
      waitWritesDrained(dut, stats, expectedWrites)
      backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

      // Zero-mask Write Miss must leave backing memory untouched and not allocate
      val zeroMissAddr = 0x0060
      val zeroBefore = backing.readBeat(zeroMissAddr, beatBytes)
      issueSingle(dut, Req(isWrite = true, addr = zeroMissAddr, data = hitWriteVal, mask = BigInt(0), source = 1, ctx = 7))
      expectedWrites += 1
      waitWritesDrained(dut, stats, expectedWrites)
      backing.readBeat(zeroMissAddr, beatBytes) shouldBe zeroBefore
      stats.readCmds shouldBe 1

      // 3. Associativity capacity contract on set 0
      pulseInvalidate(dut)
      val baseReadCmds = stats.readCmds
      for (w <- 0 until param.ways) {
        val addr = w * setStride
        issueSingle(dut, Req(isWrite = false, addr = addr, source = w & 0x7, ctx = w & 0xf))._1 shouldBe
          golden.readBeat(addr, beatBytes)
      }
      stats.readCmds shouldBe (baseReadCmds + param.ways)

      for (w <- 0 until param.ways) {
        val addr = w * setStride + ((w % beatsPerLine) * beatBytes)
        issueSingle(dut, Req(isWrite = false, addr = addr, source = w & 0x7, ctx = (w + 1) & 0xf))._1 shouldBe
          golden.readBeat(addr, beatBytes)
      }
      stats.readCmds shouldBe (baseReadCmds + param.ways)

      // (ways + 1)th distinct tag in set 0 must trigger one refill
      val evictAddr = param.ways * setStride
      issueSingle(dut, Req(isWrite = false, addr = evictAddr, source = 4, ctx = 9))._1 shouldBe
        golden.readBeat(evictAddr, beatBytes)
      stats.readCmds shouldBe (baseReadCmds + param.ways + 1)

      // 4. High-latency four-quadrant hazard stress (Posted Write + cross-beat RAW + WAW + queue saturation)
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12, interBeatDelay = 1, cmdInterval = 1)
      pulseInvalidate(dut)
      val hazAddr = 0x0200
      val hazLastBeatAddr = hazAddr + (beatsPerLine - 1) * beatBytes
      val hazVal1 = BigInt("a5a55a5a" * (beatBytes / 4 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
      val hazVal2 = BigInt("deadbeef" * (beatBytes / 4 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
      val hazSeq = Seq(
        // Write Miss to beat 0 -> Read Miss to last beat (cross-beat line RAW) -> Read Hit to beat 0
        Req(isWrite = true, addr = hazAddr, data = hazVal1, mask = fullMask, source = 1, ctx = 0),
        Req(isWrite = false, addr = hazLastBeatAddr, source = 1, ctx = 1),
        Req(isWrite = false, addr = hazAddr, source = 1, ctx = 2),
        // Back-to-back Write Hit -> Write Hit -> Read Hit (same set + partial masks + non-zero beat)
        Req(isWrite = true, addr = hazLastBeatAddr, data = hazVal2, mask = halfMask, source = 2, ctx = 3),
        Req(isWrite = true, addr = hazAddr, data = hazVal2, mask = halfMask, source = 2, ctx = 4),
        Req(isWrite = true, addr = hazAddr, data = hazVal1, mask = upperMask, source = 2, ctx = 5),
        Req(isWrite = false, addr = hazAddr, source = 2, ctx = 6),
        Req(isWrite = false, addr = hazLastBeatAddr, source = 2, ctx = 7),
        // Write Hit -> evict line while write still inflight -> Read Miss (RAW after eviction)
        Req(isWrite = true, addr = hazAddr, data = hazVal2, mask = fullMask, source = 3, ctx = 8)
      ) ++ (1 to param.ways + 1).map { k =>
        Req(isWrite = false, addr = hazAddr + k * setStride, source = 4, ctx = k & 0xf)
      } :+ Req(isWrite = false, addr = hazAddr, source = 5, ctx = 0xf)

      runStream(dut, hazSeq, golden)
      expectedWrites += hazSeq.count(_.isWrite)
      waitWritesDrained(dut, stats, expectedWrites)
      stats.rawViolation shouldBe None

      // 4b. Write-queue saturation backpressure (>= 2 * writeQueueDepth back-to-back writes under slow mem)
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16, interBeatDelay = 0, cmdInterval = 3)
      val satRng = new Random(700 + writeQueueDepth)
      val satWrites = (0 until (2 * writeQueueDepth + 4)).map { i =>
        val lineAddr = 0x0400 + (i % (writeQueueDepth / 2 + 2)) * param.lineBytes
        val beatAddr = lineAddr + (i % beatsPerLine) * beatBytes
        Req(
          isWrite = true,
          addr = beatAddr,
          data = BigInt(cpuDataWidth, satRng),
          mask = (BigInt(beatBytes, satRng) | BigInt(1)) & fullMask,
          source = i & 0x7,
          ctx = i & 0xf
        )
      }
      val satReads = (0 until (writeQueueDepth / 2 + 2)).map { i =>
        Req(isWrite = false, addr = 0x0400 + i * param.lineBytes, source = i & 0x7, ctx = (i + 3) & 0xf)
      }
      runStream(dut, satWrites ++ satReads, golden)
      expectedWrites += satWrites.size
      waitWritesDrained(dut, stats, expectedWrites)
      stats.rawViolation shouldBe None

      // 5. Randomized mixed Read/Write stress with bidirectional backpressure & random mem delays
      resp.timing = BmbSimResponder.Timing.Random(responseDelay = 1 to 8, interBeatDelay = 0 to 2, seed = 99)
      val rng = new Random(2000 + param.ways * 31 + cpuDataWidth)
      val totalLines = 2 * param.ways * param.sets
      val stressReqs = (0 until 240).map { i =>
        val line = rng.nextInt(totalLines)
        val beat = rng.nextInt(beatsPerLine)
        val isWrite = rng.nextInt(3) == 0
        val data = BigInt(cpuDataWidth, rng)
        val mask = BigInt(beatBytes, rng)
        Req(
          isWrite = isWrite,
          addr = line * param.lineBytes + beat * beatBytes,
          data = data,
          mask = mask,
          source = i & 0x7,
          ctx = (i * 5) & 0xf
        )
      }
      runStream(dut, stressReqs, golden, randomRspStall = true, seed = 77)
      expectedWrites += stressReqs.count(_.isWrite)
      waitWritesDrained(dut, stats, expectedWrites)
      stats.rawViolation shouldBe None

      // Verify backing memory matches golden byte-for-byte after draining
      for (addr <- golden.snapshotKeys) {
        backing.readByte(addr) shouldBe golden.readByte(addr)
      }

      // 6. Delay-sweep invalidate across Read Miss lifecycle
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 2)
      val sweepAddr = 0x0080
      var delay = 0
      var maxObservedLatency = 0
      var keepSweeping = true
      while (keepSweeping) {
        waitWritesDrained(dut, stats, expectedWrites)
        pulseInvalidate(dut)
        val oldVal = BigInt(0x10000000L | delay)
        val newVal = BigInt(0x20000000L | delay)
        backing.writeBeat(sweepAddr, beatBytes, oldVal, fullMask)

        var rspDone = false
        var rspData = BigInt(0)
        var elapsed = 0

        driveCpuCmd(dut, Req(isWrite = false, addr = sweepAddr, source = delay & 0x7, ctx = (delay + 1) & 0xf))
        if (delay == 0) {
          backing.writeBeat(sweepAddr, beatBytes, newVal, fullMask)
          dut.io.invalidate #= true
        }
        dut.clockDomain.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        dut.io.invalidate #= false

        while (!rspDone || elapsed < delay) {
          if (delay > 0 && elapsed == delay - 1) {
            backing.writeBeat(sweepAddr, beatBytes, newVal, fullMask)
            dut.io.invalidate #= true
          }
          dut.clockDomain.waitSampling()
          dut.io.invalidate #= false
          elapsed += 1
          if (!rspDone && dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
            rspDone = true
            rspData = dut.io.cpu.rsp.data.toBigInt
            dut.io.cpu.rsp.source.toInt shouldBe (delay & 0x7)
            dut.io.cpu.rsp.context.toInt shouldBe ((delay + 1) & 0xf)
            if (elapsed > maxObservedLatency) maxObservedLatency = elapsed
          }
        }

        assert(rspData == oldVal || rspData == newVal, f"delay=$delay: unexpected rsp 0x$rspData%x")
        issueSingle(dut, Req(isWrite = false, addr = sweepAddr, source = 7, ctx = 0))._1 shouldBe newVal

        delay += 1
        if (delay > maxObservedLatency + 2) keepSweeping = false
      }

      // 7. Invalidate while Write Hit / Read Hit is backpressured at cpu.rsp & while Read Miss is RAW-halted
      val bpAddr = 0x00c0
      val preVal = BigInt(0x12345678L)
      val writeVal = BigInt(0x9abcdef0L)
      backing.writeBeat(bpAddr, beatBytes, preVal, fullMask)
      pulseInvalidate(dut)
      issueSingle(dut, Req(isWrite = false, addr = bpAddr, source = 1, ctx = 1))._1 shouldBe preVal

      dut.io.cpu.rsp.ready #= false
      driveCpuCmd(dut, Req(isWrite = true, addr = bpAddr, data = writeVal, mask = fullMask, source = 2, ctx = 2))
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      dut.io.cpu.cmd.valid #= false
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
      pulseInvalidate(dut)
      dut.io.cpu.rsp.ready #= true
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
      dut.io.cpu.rsp.source.toInt shouldBe 2
      dut.io.cpu.rsp.context.toInt shouldBe 2
      dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
      dut.io.cpu.rsp.last.toBoolean shouldBe true
      expectedWrites += 1
      waitWritesDrained(dut, stats, expectedWrites)
      backing.readBeat(bpAddr, beatBytes) shouldBe writeVal

      // Post-invalidate read MUST miss (incrementing stats.readCmds) and observe writeVal
      val readsBeforeBpCheck = stats.readCmds
      issueSingle(dut, Req(isWrite = false, addr = bpAddr, source = 3, ctx = 3))._1 shouldBe writeVal
      stats.readCmds shouldBe (readsBeforeBpCheck + 1)

      // Invalidate while a Read Hit is backpressured at cpu.rsp
      val postInvVal = BigInt(0x55aa33ccL)
      backing.writeBeat(bpAddr, beatBytes, postInvVal, fullMask)
      dut.io.cpu.rsp.ready #= false
      driveCpuCmd(dut, Req(isWrite = false, addr = bpAddr, source = 4, ctx = 5))
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      dut.io.cpu.cmd.valid #= false
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
      pulseInvalidate(dut)
      dut.io.cpu.rsp.ready #= true
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
      dut.io.cpu.rsp.data.toBigInt shouldBe writeVal
      issueSingle(dut, Req(isWrite = false, addr = bpAddr, source = 5, ctx = 6))._1 shouldBe postInvVal

      // Invalidate while a Read Miss is RAW-halted behind a slow posted write
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12)
      val rawInvAddr = 0x0100
      val rawInvVal = BigInt(0x778899aaL)
      pulseInvalidate(dut)
      issueSingle(dut, Req(isWrite = true, addr = rawInvAddr, data = rawInvVal, mask = fullMask, source = 6, ctx = 1))
      expectedWrites += 1
      driveCpuCmd(dut, Req(isWrite = false, addr = rawInvAddr, source = 6, ctx = 2))
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      dut.io.cpu.cmd.valid #= false
      dut.clockDomain.waitSampling(2)
      pulseInvalidate(dut)
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
      dut.io.cpu.rsp.data.toBigInt shouldBe rawInvVal
      waitWritesDrained(dut, stats, expectedWrites)
      stats.rawViolation shouldBe None
    }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int, Int)] = Seq(
    ("1-way, 32b cpu, 16B line (burstLen=4)", CacheParam(sizeBytes = 128, lineBytes = 16, ways = 1), 32, 4),
    ("2-way, 64b cpu, 32B line (burstLen=4)", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2), 64, 4),
    ("4-way, 128b cpu, 32B line (burstLen=2)", CacheParam(sizeBytes = 512, lineBytes = 32, ways = 4), 128, 8),
    ("2-way, 256b cpu, 32B line (burstLen=1)", CacheParam(sizeBytes = 512, lineBytes = 32, ways = 2), 256, 8)
  )

  for (((desc, param, cpuWidth, wqDepth), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadWriteCache ($desc)" should "pass WT/WNA, four-quadrant hazard, random stress, and invalidate sweep" in {
      verifyCacheConfig(param, cpuWidth, wqDepth, s"rwcache_matrix_$idx")
    }
  }

  "ReadWriteCache through BmbDownSizerBridge (256b -> 64b mem)" should "pass mixed masked writes, RAW hazards, and random stress" in {
    val param = CacheParam(sizeBytes = 512, lineBytes = 32, ways = 2)
    val cpuParam = makeCpuParam(dataWidth = 256)
    val narrowMemWidth = 64

    class DownsizedReadWriteCache extends Component {
      val cache = new ReadWriteCache(param, cpuParam, writeQueueDepth = 8)
      val downsizedMem = cache.io.mem.resize(narrowMemWidth)
      val io = new Bundle {
        val cpu = slave(Bmb(cpuParam))
        val mem = master(Bmb(downsizedMem.p))
        val invalidate = in Bool ()
      }
      cache.io.cpu << io.cpu
      io.mem << downsizedMem
      cache.io.invalidate := io.invalidate
    }

    SimConfig.compile(new DownsizedReadWriteCache).doSim("rwcache_downsizer_256_to_64") { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      dut.io.cpu.cmd.valid #= false
      dut.io.cpu.rsp.ready #= true
      dut.io.invalidate #= false

      val backing = new ByteMem
      val golden = new ByteMem
      val beatBytes = 32
      val fullMask = (BigInt(1) << beatBytes) - 1
      val resp = BmbSimResponder.attach(
        bus = dut.io.mem,
        cd = cd,
        readBeat = (addr, bytes) => backing.readBeat(addr.toInt, bytes),
        writeBeat = (addr, bytes, data, mask) => backing.writeBeat(addr.toInt, bytes, data, mask),
        timing = BmbSimResponder.Timing.Random(responseDelay = 1 to 6, interBeatDelay = 0 to 2, seed = 123)
      )
      cd.waitSampling(2)

      val rng = new Random(9001)
      val reqs = Seq(
        Req(isWrite = true, addr = 0x0040, data = BigInt(256, rng), mask = fullMask, source = 0, ctx = 1),
        Req(isWrite = false, addr = 0x0040, source = 0, ctx = 2),
        Req(isWrite = true, addr = 0x0040, data = BigInt(256, rng), mask = BigInt(0), source = 1, ctx = 3),
        Req(isWrite = false, addr = 0x0040, source = 1, ctx = 4)
      ) ++ (0 until 160).map { i =>
        val line = rng.nextInt(24)
        val isWrite = rng.nextInt(3) == 0
        Req(
          isWrite = isWrite,
          addr = line * 32,
          data = BigInt(256, rng),
          mask = if (i % 17 == 0) BigInt(0) else BigInt(beatBytes, rng),
          source = i & 0x7,
          ctx = i & 0xf
        )
      }

      val expected = mutable.Queue[(Boolean, BigInt, Int, Int)]()
      val rspThread = fork {
        var received = 0
        while (received < reqs.size) {
          dut.io.cpu.rsp.ready #= (rng.nextInt(3) != 0)
          cd.waitSampling()
          if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
            val (expIsWrite, expData, expSrc, expCtx) = expected.dequeue()
            dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
            dut.io.cpu.rsp.last.toBoolean shouldBe true
            dut.io.cpu.rsp.source.toInt shouldBe expSrc
            dut.io.cpu.rsp.context.toInt shouldBe expCtx
            if (!expIsWrite) dut.io.cpu.rsp.data.toBigInt shouldBe expData
            received += 1
          }
        }
        dut.io.cpu.rsp.ready #= true
      }

      for (req <- reqs) {
        val expData =
          if (req.isWrite) {
            golden.writeBeat(req.addr, beatBytes, req.data, req.mask)
            BigInt(0)
          } else {
            golden.readBeat(req.addr, beatBytes)
          }
        expected.enqueue((req.isWrite, expData, req.source, req.ctx))
        dut.io.cpu.cmd.valid #= true
        dut.io.cpu.cmd.last #= true
        dut.io.cpu.cmd.opcode #= (if (req.isWrite) Bmb.Cmd.Opcode.WRITE else Bmb.Cmd.Opcode.READ)
        dut.io.cpu.cmd.address #= req.addr
        dut.io.cpu.cmd.length #= (beatBytes - 1)
        dut.io.cpu.cmd.data #= req.data
        dut.io.cpu.cmd.mask #= req.mask
        dut.io.cpu.cmd.source #= req.source
        dut.io.cpu.cmd.context #= req.ctx
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      }
      dut.io.cpu.cmd.valid #= false
      rspThread.join()

      // Drain remaining posted writes through BmbDownSizerBridge and verify byte-exact backing memory
      cd.waitSampling(200)
      resp.cmdCount should be >= reqs.count(_.isWrite)
      for (addr <- golden.snapshotKeys) {
        backing.readByte(addr) shouldBe golden.readByte(addr)
      }
    }
  }
}
