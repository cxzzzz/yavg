package yavg.lib.cache

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib.{Event, master, slave}
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}

import yavg.rtl.lib.cache.{CacheParam, ReadWriteCache}
import yavg.test.runner.BmbSimResponder

class ReadWriteCacheCases extends AnyFlatSpec with Matchers {

  private case class Req(
      isWrite: Boolean,
      addr: Int,
      data: BigInt = BigInt(0),
      mask: BigInt = BigInt(0),
      source: Int = -1, // < 0 means auto-allocate an unused BMB source
      ctx: Int = 0
  )

  private case class ExpectedRsp(isWrite: Boolean, data: BigInt, ctx: Int, seq: Int)

  private def makeCpuParam(
      dataWidth: Int,
      addrWidth: Int = 16,
      sourceCount: Int = 8,
      contextWidth: Int = 4,
      canMask: Boolean = true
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
        canMask = canMask,
        maximumPendingTransaction = 1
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
    var inflightReads: Int = 0
    var maxInflightReads: Int = 0
    var rawViolation: Option[String] = None
    var stabilityViolation: Option[String] = None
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
        inflightReads += 1
        if (inflightReads > maxInflightReads) maxInflightReads = inflightReads
        if (inflightWriteLines.getOrElse(lineAddr, 0) > 0 && rawViolation.isEmpty) {
          rawViolation = Some(
            f"RAW violation: mem READ to 0x$addr%x while write to line 0x$lineAddr%x is unacknowledged"
          )
        }
      }
    }

    def onRsp(isWrite: Boolean): Unit = {
      if (isWrite) {
        writeRsps += 1
        val lineAddr = inflightWriteQueue.dequeue()
        val cnt = inflightWriteLines(lineAddr) - 1
        if (cnt == 0) inflightWriteLines.remove(lineAddr) else inflightWriteLines(lineAddr) = cnt
      } else {
        inflightReads -= 1
      }
    }
  }

  private def attachBmbMonitors(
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

    // Monitors io.mem RAW/counts + valid&&!ready payload stability on both io.mem.cmd and io.cpu.rsp.
    fork {
      val cmdIsWriteQueue = mutable.Queue[Boolean]()
      var prevMemCmd: Option[(Int, Long, Int, BigInt, BigInt, Int, Boolean)] = None
      var prevCpuRsp: Option[(Int, BigInt, Int, Int, Boolean)] = None

      val memHasCtx = mem.p.access.contextWidth > 0
      val cpuHasSrc = cpu.p.access.sourceWidth > 0
      val cpuHasCtx = cpu.p.access.contextWidth > 0

      while (true) {
        cd.waitSampling()

        // Check io.mem.cmd valid && !ready payload stability
        if (mem.cmd.valid.toBoolean) {
          val cur = (
            mem.cmd.opcode.toInt,
            mem.cmd.address.toLong,
            if (mem.p.access.lengthWidth > 0) mem.cmd.length.toInt else 0,
            if (mem.p.access.canWrite) mem.cmd.data.toBigInt else BigInt(0),
            if (mem.p.access.canMask) mem.cmd.mask.toBigInt else BigInt(0),
            if (memHasCtx) mem.cmd.context.toInt else 0,
            mem.cmd.last.toBoolean
          )
          prevMemCmd.foreach { prev =>
            if (prev != cur && stats.stabilityViolation.isEmpty) {
              stats.stabilityViolation = Some(s"io.mem.cmd payload mutated while stalled: $prev -> $cur")
            }
          }
          prevMemCmd = if (mem.cmd.ready.toBoolean) None else Some(cur)
        } else {
          if (prevMemCmd.isDefined && stats.stabilityViolation.isEmpty) {
            stats.stabilityViolation = Some("io.mem.cmd valid dropped while !ready")
          }
          prevMemCmd = None
        }

        // Check io.cpu.rsp valid && !ready payload stability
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
              stats.stabilityViolation = Some(s"io.cpu.rsp payload mutated while stalled: $prev -> $cur")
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
          val isWrite = mem.cmd.opcode.toInt == Bmb.Cmd.Opcode.WRITE
          val addr = mem.cmd.address.toLong
          stats.onCmd(isWrite, addr, lineBytes)
          cmdIsWriteQueue.enqueue(isWrite)
        }
        if (mem.rsp.valid.toBoolean && mem.rsp.ready.toBoolean && mem.rsp.last.toBoolean) {
          stats.onRsp(cmdIsWriteQueue.dequeue())
        }
      }
    }

    handle
  }

  private def driveCpuCmd(cpu: Bmb, req: Req, src: Int): Unit = {
    val beatBytes = cpu.p.access.byteCount
    cpu.cmd.valid #= true
    cpu.cmd.last #= true
    cpu.cmd.opcode #= (if (req.isWrite) Bmb.Cmd.Opcode.WRITE else Bmb.Cmd.Opcode.READ)
    cpu.cmd.address #= req.addr
    if (cpu.p.access.lengthWidth > 0) cpu.cmd.length #= (beatBytes - 1)
    cpu.cmd.data #= req.data
    if (cpu.p.access.canMask) cpu.cmd.mask #= req.mask
    if (cpu.p.access.sourceWidth > 0) cpu.cmd.source #= src
    if (cpu.p.access.contextWidth > 0) cpu.cmd.context #= req.ctx
  }

  private def initInputs(cpu: Bmb, inv: Event): Unit = {
    driveCpuCmd(cpu, Req(isWrite = false, addr = 0), src = 0)
    cpu.cmd.valid #= false
    cpu.rsp.ready #= true
    inv.valid #= false
  }

  private def doInvalidate(inv: Event, cd: ClockDomain): Unit = {
    inv.valid #= true
    cd.waitSamplingWhere(inv.ready.toBoolean)
    inv.valid #= false
  }

  private def waitWritesDrained(
      cd: ClockDomain,
      stats: MemStats,
      expectedWriteRsps: Int,
      maxCycles: Int = 600
  ): Unit = {
    var waited = 0
    while (stats.writeRsps < expectedWriteRsps) {
      assert(
        waited < maxCycles,
        s"ReadWriteCache write responses stalled at ${stats.writeRsps}/$expectedWriteRsps after $maxCycles cycles"
      )
      cd.waitSampling()
      waited += 1
    }
  }

  private def issueSingle(cpu: Bmb, cd: ClockDomain, req: Req): (BigInt, Int, Int) = {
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

  private case class StreamResult(cycles: Int, rspSeqOrder: Seq[Int])

  /** Multi-source OOO BMB stream driver enforcing <= 1 in-flight transaction per BMB source. */
  private def runStream(
      cpu: Bmb,
      cd: ClockDomain,
      reqs: Seq[Req],
      golden: ByteMem,
      randomRspStall: Boolean = false,
      seed: Int = 17
  ): StreamResult = {
    val beatBytes = cpu.p.access.byteCount
    val fullMask = (BigInt(1) << beatBytes) - 1
    val sourceCount = 1 << cpu.p.access.sourceWidth
    val hasSrc = cpu.p.access.sourceWidth > 0
    val hasCtx = cpu.p.access.contextWidth > 0
    val rng = new Random(seed)

    val inflight = mutable.Map[Int, ExpectedRsp]()
    val rspOrder = mutable.ArrayBuffer[Int]()
    var cycles = 0

    val rspThread = fork {
      var received = 0
      while (received < reqs.size) {
        cpu.rsp.ready #= (if (randomRspStall) rng.nextInt(3) != 0 else true)
        cd.waitSampling()
        cycles += 1
        if (cpu.rsp.valid.toBoolean && cpu.rsp.ready.toBoolean) {
          val gotSrc = if (hasSrc) cpu.rsp.source.toInt else 0
          val gotCtx = if (hasCtx) cpu.rsp.context.toInt else 0
          val gotData = cpu.rsp.data.toBigInt
          assert(
            cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && cpu.rsp.last.toBoolean,
            s"Bad BMB rsp status/last at rsp #$received"
          )
          val exp = inflight
            .remove(gotSrc)
            .getOrElse(throw new AssertionError(s"Unexpected response for idle source $gotSrc at rsp #$received"))
          assert(
            gotCtx == exp.ctx && (exp.isWrite || gotData == exp.data),
            f"Mismatch at seq=${exp.seq} (isWrite=${exp.isWrite}, src=$gotSrc): got (0x$gotData%x, ctx=$gotCtx), expected (0x${exp.data}%x, ctx=${exp.ctx})"
          )
          rspOrder += exp.seq
          received += 1
        }
      }
      cpu.rsp.ready #= true
    }

    var nextAutoSrc = 0
    for ((req, idx) <- reqs.zipWithIndex) {
      val src =
        if (!hasSrc) {
          while (inflight.nonEmpty) {
            cpu.cmd.valid #= false
            cd.waitSampling()
          }
          0
        } else if (req.source >= 0) {
          while (inflight.contains(req.source)) {
            cpu.cmd.valid #= false
            cd.waitSampling()
          }
          req.source
        } else {
          while (inflight.size >= sourceCount) {
            cpu.cmd.valid #= false
            cd.waitSampling()
          }
          while (inflight.contains(nextAutoSrc)) {
            nextAutoSrc = (nextAutoSrc + 1) % sourceCount
          }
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
    StreamResult(cycles, rspOrder.toSeq)
  }

  private def verifyCacheConfig(
      param: CacheParam,
      cpuDataWidth: Int,
      writeQueueDepth: Int,
      mshrCount: Int,
      waitCount: Int,
      simName: String,
      contextWidth: Int = 4
  ): Unit = {
    val cpuParam = makeCpuParam(dataWidth = cpuDataWidth, sourceCount = 8, contextWidth = contextWidth)
    val beatBytes = cpuDataWidth / 8
    val beatsPerLine = param.lineBytes / beatBytes
    val setStride = param.sets * param.lineBytes
    val fullMask = (BigInt(1) << beatBytes) - 1
    val hasCtx = contextWidth > 0

    SimConfig
      .compile(
        new ReadWriteCache(
          param.copy(mshrCount = mshrCount, waitCount = waitCount),
          cpuParam,
          writeQueueDepth = writeQueueDepth
        )
      )
      .doSim(simName) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10)
        initInputs(dut.io.cpu, dut.io.invalidate)
        val backing = new ByteMem
        val golden = new ByteMem
        val stats = new MemStats
        val resp = attachBmbMonitors(dut.io.cpu, dut.io.mem, param.lineBytes, cd, backing, stats)
        cd.waitSampling(2)

        var expectedWrites = 0

        // 1. Write Miss (WNA): must NOT allocate line, must update backing memory
        val wnaAddr = 0x0040
        val wnaVal = BigInt("1122334455667788" * (beatBytes / 8 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
        val halfMask = (BigInt(1) << (beatBytes / 2 max 1)) - 1
        golden.writeBeat(wnaAddr, beatBytes, wnaVal, halfMask)
        issueSingle(dut.io.cpu, cd, Req(isWrite = true, addr = wnaAddr, data = wnaVal, mask = halfMask, source = 1, ctx = 3))
        expectedWrites += 1
        stats.readCmds shouldBe 0
        waitWritesDrained(cd, stats, expectedWrites)
        stats.writeCmds shouldBe expectedWrites
        backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

        val (r0, s0, c0) = issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = wnaAddr, source = 2, ctx = 5))
        r0 shouldBe golden.readBeat(wnaAddr, beatBytes)
        s0 shouldBe 2
        c0 shouldBe (if (hasCtx) 5 else 0)
        stats.readCmds shouldBe 1

        // 2. Write Hit (partial byte mask & mask==0) -> immediate back-to-back Read Hit
        val hitWriteVal = (~wnaVal) & ((BigInt(1) << cpuDataWidth) - 1)
        val upperMask = fullMask ^ halfMask
        val hitSeq = Seq(
          Req(isWrite = true, addr = wnaAddr, data = hitWriteVal, mask = upperMask, ctx = 1),
          Req(isWrite = true, addr = wnaAddr, data = BigInt(0), mask = BigInt(0), ctx = 2),
          Req(isWrite = false, addr = wnaAddr, ctx = 3),
          Req(isWrite = false, addr = wnaAddr + ((beatsPerLine - 1) * beatBytes), ctx = 4)
        )
        runStream(dut.io.cpu, cd, hitSeq, golden)
        expectedWrites += hitSeq.count(_.isWrite)
        stats.readCmds shouldBe 1
        waitWritesDrained(cd, stats, expectedWrites)
        backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

        val zeroMissAddr = 0x0060
        val zeroBefore = backing.readBeat(zeroMissAddr, beatBytes)
        issueSingle(dut.io.cpu, cd, Req(isWrite = true, addr = zeroMissAddr, data = hitWriteVal, mask = BigInt(0), source = 1, ctx = 7))
        expectedWrites += 1
        waitWritesDrained(cd, stats, expectedWrites)
        backing.readBeat(zeroMissAddr, beatBytes) shouldBe zeroBefore
        stats.readCmds shouldBe 1

        // 3. Associativity capacity contract on set 0
        doInvalidate(dut.io.invalidate, cd)
        val baseReadCmds = stats.readCmds
        for (w <- 0 until param.ways) {
          val addr = w * setStride
          issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addr, source = w & 0x7, ctx = w & 0xf))._1 shouldBe
            golden.readBeat(addr, beatBytes)
        }
        stats.readCmds shouldBe (baseReadCmds + param.ways)

        for (w <- 0 until param.ways) {
          val addr = w * setStride + ((w % beatsPerLine) * beatBytes)
          issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addr, source = w & 0x7, ctx = (w + 1) & 0xf))._1 shouldBe
            golden.readBeat(addr, beatBytes)
        }
        stats.readCmds shouldBe (baseReadCmds + param.ways)

        val evictAddr = param.ways * setStride
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = evictAddr, source = 4, ctx = 9))._1 shouldBe
          golden.readBeat(evictAddr, beatBytes)
        stats.readCmds shouldBe (baseReadCmds + param.ways + 1)

        // 4. Non-blocking Hit-under-Miss when MSHR table is not full (warm Hit MUST overtake slow cold Miss)
        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 20, interBeatDelay = 0, cmdInterval = 1)
          doInvalidate(dut.io.invalidate, cd)
          val warmAddr = 0x0100
          val coldAddr = 0x0120
          issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = warmAddr, source = 0, ctx = 1))._1 shouldBe
            golden.readBeat(warmAddr, beatBytes)
          val humRes = runStream(
            dut.io.cpu,
            cd,
            Seq(
              Req(isWrite = false, addr = coldAddr, source = 1, ctx = 2),
              Req(isWrite = false, addr = warmAddr, source = 2, ctx = 3)
            ),
            golden
          )
          humRes.rspSeqOrder shouldBe Seq(1, 0)
        }

        // 5. Miss-under-Miss (MLP >= 2): concurrent cold reads overlap on io.mem
        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 20, interBeatDelay = 0, cmdInterval = 1)
          doInvalidate(dut.io.invalidate, cd)
          stats.maxInflightReads = 0
          val numConcurrent = mshrCount min param.sets
          val mumReqs = (0 until numConcurrent).map { i =>
            Req(isWrite = false, addr = 0x0200 + i * param.lineBytes, source = i, ctx = i & 0xf)
          }
          runStream(dut.io.cpu, cd, mumReqs, golden)
          stats.maxInflightReads should be >= 2
        }

        // 6. Secondary Miss Merging: multi-beat, same-beat multi-waiter with rsp stalls, & full refill/last-beat sweep
        if (waitCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16, interBeatDelay = 0, cmdInterval = 1)
          // 6a. Same-beat multi-waiter under random cpu.rsp.ready stalls
          doInvalidate(dut.io.invalidate, cd)
          val sameBeatAddr = 0x0300
          val readsBeforeSame = stats.readCmds
          val sameBeatCount = waitCount min 4
          val sameBeatReqs = (0 until sameBeatCount).map { i =>
            Req(isWrite = false, addr = sameBeatAddr, source = i, ctx = (i + 1) & 0xf)
          }
          runStream(dut.io.cpu, cd, sameBeatReqs, golden, randomRspStall = true, seed = 31)
          stats.readCmds shouldBe (readsBeforeSame + 1)

          // 6b. Multi-beat secondary merge across beats of the same line
          doInvalidate(dut.io.invalidate, cd)
          val mergeBase = 0x0340
          val readsBeforeMerge = stats.readCmds
          val mergeReqs = (0 until (waitCount min 4)).map { i =>
            Req(isWrite = false, addr = mergeBase + (i % beatsPerLine) * beatBytes, source = i, ctx = (i + 2) & 0xf)
          }
          runStream(dut.io.cpu, cd, mergeReqs, golden)
          stats.readCmds shouldBe (readsBeforeMerge + 1)

          // 6c. Sweep secondary miss arrival across mid-refill & exact last-beat completion boundary
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 6, interBeatDelay = 1)
          val maxSweepDelay = 6 + beatsPerLine * 2 + 6
          for (secDelay <- 0 to maxSweepDelay) {
            doInvalidate(dut.io.invalidate, cd)
            val secBase = 0x0380
            val exp0 = golden.readBeat(secBase, beatBytes)
            val readsBeforeSweep = stats.readCmds

            val received = mutable.Map[Int, BigInt]()
            val rspWatch = fork {
              while (received.size < 2) {
                cd.waitSampling()
                if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                  received(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toBigInt
                }
              }
            }

            driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = secBase, ctx = 1), src = 0)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false
            if (secDelay > 0) cd.waitSampling(secDelay)
            driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = secBase, ctx = 2), src = 1)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false
            rspWatch.join()

            received(0) shouldBe exp0
            received(1) shouldBe exp0
            stats.readCmds shouldBe (readsBeforeSweep + 1)
          }
        }

        // 7. Write WAR against active MSHR (partial mask + cross-beat + behind secondary miss)
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 14, interBeatDelay = 1)
        doInvalidate(dut.io.invalidate, cd)
        val warAddr = 0x0400
        val warLastBeat = warAddr + (beatsPerLine - 1) * beatBytes
        val warNewVal = BigInt("cafebabe12345678" * (beatBytes / 8 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
        val readsBeforeWar = stats.readCmds
        val warSeq =
          Seq(Req(isWrite = false, addr = warAddr, source = 0, ctx = 1)) ++
            (if (waitCount >= 2) Seq(Req(isWrite = false, addr = warLastBeat, source = 1, ctx = 2)) else Seq.empty) ++
            Seq(Req(isWrite = true, addr = warLastBeat, data = warNewVal, mask = halfMask, source = 2, ctx = 3))
        runStream(dut.io.cpu, cd, warSeq, golden)
        expectedWrites += 1
        stats.readCmds shouldBe (readsBeforeWar + 1)
        // Follow-up Read MUST hit SRAM with partial-mask merged value (zero extra memory reads!)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = warLastBeat, source = 3, ctx = 4))._1 shouldBe
          golden.readBeat(warLastBeat, beatBytes)
        stats.readCmds shouldBe (readsBeforeWar + 1)
        waitWritesDrained(cd, stats, expectedWrites)
        backing.readBeat(warLastBeat, beatBytes) shouldBe golden.readBeat(warLastBeat, beatBytes)
        stats.rawViolation shouldBe None

        // 8. Same-set concurrent misses (verifies reservedWays avoids victimWay collision)
        doInvalidate(dut.io.invalidate, cd)
        val sameSetFillReqs = (0 until param.ways).map { w =>
          Req(isWrite = false, addr = w * setStride + ((w % beatsPerLine) * beatBytes), source = w & 0x7, ctx = w & 0xf)
        }
        runStream(dut.io.cpu, cd, sameSetFillReqs, golden)
        val readsAfterSameSet = stats.readCmds
        for (w <- 0 until param.ways) {
          val addr = w * setStride + ((w % beatsPerLine) * beatBytes)
          issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addr, source = w & 0x7, ctx = 0))._1 shouldBe
            golden.readBeat(addr, beatBytes)
        }
        stats.readCmds shouldBe readsAfterSameSet

        val extraSetAddr = param.ways * setStride + ((param.ways % beatsPerLine) * beatBytes)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = extraSetAddr, source = 0, ctx = 0))._1 shouldBe
          golden.readBeat(extraSetAddr, beatBytes)
        stats.readCmds shouldBe (readsAfterSameSet + 1)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = extraSetAddr, source = 1, ctx = 0))._1 shouldBe
          golden.readBeat(extraSetAddr, beatBytes)
        stats.readCmds shouldBe (readsAfterSameSet + 1)

        // 9. Drain-before-Invalidate: drains in-flight MSHR & posted writes before firing invalidate, holding off new cmds
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16, interBeatDelay = 0)
        doInvalidate(dut.io.invalidate, cd)
        val drainAddr = 0x0480
        val oldDrainVal = BigInt(0x11112222L)
        val newFreshVal = BigInt(0x33334444L)
        backing.writeBeat(drainAddr, beatBytes, oldDrainVal, fullMask)
        golden.writeBeat(drainAddr, beatBytes, newFreshVal, fullMask)

        val drainGot = mutable.Map[Int, BigInt]()
        val drainWatch = fork {
          while (drainGot.size < 2) {
            cd.waitSampling()
            if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
              drainGot(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toBigInt
            }
          }
        }
        // Launch R1 -> wait until R1's mem.cmd fires into backing memory (capturing oldDrainVal)
        val readsBeforeDrain = stats.readCmds
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = drainAddr, ctx = 1), src = 0)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSamplingWhere(stats.readCmds > readsBeforeDrain)
        // Update memory + assert invalidate while R1 is in flight, and simultaneously present R2
        backing.writeBeat(drainAddr, beatBytes, newFreshVal, fullMask)
        dut.io.invalidate.valid #= true
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = drainAddr, ctx = 2), src = 1)
        var sawBlockedInv = false
        var invFired = false
        while (!invFired) {
          cd.waitSampling()
          assert(!dut.io.cpu.cmd.ready.toBoolean, "io.cpu.cmd must stay blocked while invalidate.valid is asserted")
          if (dut.io.invalidate.ready.toBoolean) invFired = true else sawBlockedInv = true
        }
        sawBlockedInv shouldBe true
        dut.io.invalidate.valid #= false
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        drainWatch.join()
        drainGot(0) shouldBe oldDrainVal
        drainGot(1) shouldBe newFreshVal

        // Also verify invalidate waits for in-flight posted write to drain to memory before firing
        val drainWriteAddr = 0x04c0
        val drainWriteVal = BigInt(0x76543210L)
        golden.writeBeat(drainWriteAddr, beatBytes, drainWriteVal, fullMask)
        issueSingle(dut.io.cpu, cd, Req(isWrite = true, addr = drainWriteAddr, data = drainWriteVal, mask = fullMask, source = 2, ctx = 1))
        expectedWrites += 1
        val writeRspsBeforeInv = stats.writeRsps
        doInvalidate(dut.io.invalidate, cd)
        stats.writeRsps shouldBe expectedWrites
        assert(stats.writeRsps > writeRspsBeforeInv, "invalidate must wait until in-flight posted write drains")
        backing.readBeat(drainWriteAddr, beatBytes) shouldBe drainWriteVal

        // 10. High-latency four-quadrant hazard stress + write-queue saturation
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12, interBeatDelay = 1, cmdInterval = 1)
        doInvalidate(dut.io.invalidate, cd)
        val hazAddr = 0x0500
        val hazLastBeatAddr = hazAddr + (beatsPerLine - 1) * beatBytes
        val hazVal1 = BigInt("a5a55a5a" * (beatBytes / 4 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
        val hazVal2 = BigInt("deadbeef" * (beatBytes / 4 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
        val hazSeq = Seq(
          Req(isWrite = true, addr = hazAddr, data = hazVal1, mask = fullMask, ctx = 0),
          Req(isWrite = false, addr = hazLastBeatAddr, ctx = 1),
          Req(isWrite = false, addr = hazAddr, ctx = 2),
          Req(isWrite = true, addr = hazLastBeatAddr, data = hazVal2, mask = halfMask, ctx = 3),
          Req(isWrite = true, addr = hazAddr, data = hazVal2, mask = halfMask, ctx = 4),
          Req(isWrite = true, addr = hazAddr, data = hazVal1, mask = upperMask, ctx = 5),
          Req(isWrite = false, addr = hazAddr, ctx = 6),
          Req(isWrite = false, addr = hazLastBeatAddr, ctx = 7),
          Req(isWrite = true, addr = hazAddr, data = hazVal2, mask = fullMask, ctx = 8)
        ) ++ (1 to param.ways + 1).map { k =>
          Req(isWrite = false, addr = hazAddr + k * setStride, ctx = k & 0xf)
        } :+ Req(isWrite = false, addr = hazAddr, ctx = 0xf)

        runStream(dut.io.cpu, cd, hazSeq, golden)
        expectedWrites += hazSeq.count(_.isWrite)
        waitWritesDrained(cd, stats, expectedWrites)
        stats.rawViolation shouldBe None

        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16, interBeatDelay = 0, cmdInterval = 3)
        val satRng = new Random(700 + writeQueueDepth)
        val satWrites = (0 until (2 * writeQueueDepth + 4)).map { i =>
          val lineAddr = 0x0600 + (i % (writeQueueDepth / 2 + 2)) * param.lineBytes
          val beatAddr = lineAddr + (i % beatsPerLine) * beatBytes
          Req(
            isWrite = true,
            addr = beatAddr,
            data = BigInt(cpuDataWidth, satRng),
            mask = (BigInt(beatBytes, satRng) | BigInt(1)) & fullMask,
            ctx = i & 0xf
          )
        }
        val satReads = (0 until (writeQueueDepth / 2 + 2)).map { i =>
          Req(isWrite = false, addr = 0x0600 + i * param.lineBytes, ctx = (i + 3) & 0xf)
        }
        runStream(dut.io.cpu, cd, satWrites ++ satReads, golden)
        expectedWrites += satWrites.size
        waitWritesDrained(cd, stats, expectedWrites)
        stats.rawViolation shouldBe None

        // 11. Randomized mixed Read/Write stress with multi-source OOO + bidirectional backpressure
        resp.timing = BmbSimResponder.Timing.Random(
          responseDelay = 1 to 10, interBeatDelay = 0 to 2, cmdReadyProb = 0.5, seed = 99
        )
        val rng = new Random(2000 + param.ways * 31 + cpuDataWidth + mshrCount * 7)
        val totalLines = 2 * param.ways * param.sets
        val stressReqs = (0 until 320).map { i =>
          val line = rng.nextInt(totalLines)
          val beat = rng.nextInt(beatsPerLine)
          val isWrite = rng.nextInt(3) == 0
          Req(
            isWrite = isWrite,
            addr = line * param.lineBytes + beat * beatBytes,
            data = BigInt(cpuDataWidth, rng),
            mask = BigInt(beatBytes, rng),
            ctx = (i * 5) & 0xf
          )
        }
        runStream(dut.io.cpu, cd, stressReqs, golden, randomRspStall = true, seed = 77)
        expectedWrites += stressReqs.count(_.isWrite)
        waitWritesDrained(cd, stats, expectedWrites)
        stats.rawViolation shouldBe None

        for (addr <- golden.snapshotKeys) {
          backing.readByte(addr) shouldBe golden.readByte(addr)
        }

        // 12. Delay-sweep Event invalidate across Read Miss lifecycle + multi-MSHR in-flight drain-before-invalidate
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 4)
        val sweepAddr = 0x0080
        var delay = 0
        var maxObservedLatency = 0
        var keepSweeping = true
        while (keepSweeping) {
          waitWritesDrained(cd, stats, expectedWrites)
          doInvalidate(dut.io.invalidate, cd)
          val oldVal = BigInt(0x10000000L | delay)
          val newVal = BigInt(0x20000000L | delay)
          backing.writeBeat(sweepAddr, beatBytes, oldVal, fullMask)

          var rspDone = false
          var invDone = false
          var rspData = BigInt(0)
          var elapsed = 0

          driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = sweepAddr, ctx = (delay + 1) & 0xf), src = delay & 0x7)
          cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
          dut.io.cpu.cmd.valid #= false

          while (!rspDone || !invDone) {
            if (!invDone && elapsed >= delay) {
              backing.writeBeat(sweepAddr, beatBytes, newVal, fullMask)
              dut.io.invalidate.valid #= true
            }
            cd.waitSampling()
            elapsed += 1
            if (!rspDone && dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
              rspDone = true
              rspData = dut.io.cpu.rsp.data.toBigInt
              dut.io.cpu.rsp.source.toInt shouldBe (delay & 0x7)
              if (hasCtx) dut.io.cpu.rsp.context.toInt shouldBe ((delay + 1) & 0xf)
              if (elapsed > maxObservedLatency) maxObservedLatency = elapsed
            }
            if (!invDone && dut.io.invalidate.valid.toBoolean && dut.io.invalidate.ready.toBoolean) {
              invDone = true
              dut.io.invalidate.valid #= false
            }
          }

          assert(rspData == oldVal || rspData == newVal, f"delay=$delay: unexpected rsp 0x$rspData%x")
          issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = sweepAddr, source = 7, ctx = 0))._1 shouldBe newVal

          delay += 1
          if (delay > maxObservedLatency + 2) keepSweeping = false
        }

        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12)
          doInvalidate(dut.io.invalidate, cd)
          val addrs = (0 until (mshrCount min param.sets)).map(i => 0x0700 + i * param.lineBytes)
          val oldVals = addrs.zipWithIndex.map { case (a, i) =>
            val v = BigInt(0x30000000L + i)
            backing.writeBeat(a, beatBytes, v, fullMask)
            v
          }
          val newVals = addrs.zipWithIndex.map { case (_, i) => BigInt(0x40000000L + i) }

          val got = mutable.Map[Int, BigInt]()
          val watch = fork {
            while (got.size < addrs.size) {
              cd.waitSampling()
              if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                got(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toBigInt
              }
            }
          }

          for ((a, i) <- addrs.zipWithIndex) {
            driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = a, ctx = i), src = i)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
          }
          dut.io.cpu.cmd.valid #= false
          cd.waitSampling(2)
          for ((a, v) <- addrs.zip(newVals)) backing.writeBeat(a, beatBytes, v, fullMask)
          doInvalidate(dut.io.invalidate, cd)
          watch.join()

          for (i <- addrs.indices) {
            assert(got(i) == oldVals(i) || got(i) == newVals(i))
            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addrs(i), source = 7, ctx = 0))._1 shouldBe newVals(i)
          }
        }

        // 13. Event invalidate while Write Hit / Read Hit is backpressured at cpu.rsp
        val bpAddr = 0x00c0
        val preVal = BigInt(0x12345678L)
        val writeVal = BigInt(0x9abcdef0L)
        backing.writeBeat(bpAddr, beatBytes, preVal, fullMask)
        doInvalidate(dut.io.invalidate, cd)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 1, ctx = 1))._1 shouldBe preVal

        dut.io.cpu.rsp.ready #= false
        driveCpuCmd(dut.io.cpu, Req(isWrite = true, addr = bpAddr, data = writeVal, mask = fullMask, ctx = 2), src = 2)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
        doInvalidate(dut.io.invalidate, cd)
        dut.io.cpu.rsp.ready #= true
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
        dut.io.cpu.rsp.source.toInt shouldBe 2
        if (hasCtx) dut.io.cpu.rsp.context.toInt shouldBe 2
        dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
        dut.io.cpu.rsp.last.toBoolean shouldBe true
        expectedWrites += 1
        stats.writeRsps shouldBe expectedWrites
        backing.readBeat(bpAddr, beatBytes) shouldBe writeVal

        val readsBeforeBpCheck = stats.readCmds
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 3, ctx = 3))._1 shouldBe writeVal
        stats.readCmds shouldBe (readsBeforeBpCheck + 1)

        val postInvVal = BigInt(0x55aa33ccL)
        backing.writeBeat(bpAddr, beatBytes, postInvVal, fullMask)
        dut.io.cpu.rsp.ready #= false
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = bpAddr, ctx = 5), src = 4)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
        doInvalidate(dut.io.invalidate, cd)
        dut.io.cpu.rsp.ready #= true
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
        dut.io.cpu.rsp.data.toBigInt shouldBe writeVal
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 5, ctx = 6))._1 shouldBe postInvVal

        stats.rawViolation shouldBe None
        stats.stabilityViolation shouldBe None
      }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int, Int, Int, Int, Int)] = Seq(
    ("1-way, 32b cpu, 16B line (burstLen=4, mshr=2/wait=4)", CacheParam(128, 16, 1), 32, 4, 2, 4, 4),
    ("2-way, 64b cpu, 32B line (burstLen=4, mshr=4/wait=8)", CacheParam(256, 32, 2), 64, 4, 4, 8, 4),
    ("4-way, 128b cpu, 32B line (burstLen=2, mshr=4/wait=8)", CacheParam(512, 32, 4), 128, 8, 4, 8, 4),
    ("2-way, 256b cpu, 32B line (burstLen=1, mshr=4/wait=8, ctx=0)", CacheParam(512, 32, 2), 256, 8, 4, 8, 0),
    ("2-way, 64b cpu, 32B line (single-MSHR burstLen=4, mshr=1/wait=3)", CacheParam(256, 32, 2), 64, 4, 1, 3, 4)
  )

  for (((desc, param, cpuWidth, wqDepth, mshrCnt, waitCnt, ctxW), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadWriteCache ($desc)" should "pass WT/WNA, non-blocking MSHR, WAR/RAW, stability, and invalidate sweep" in {
      verifyCacheConfig(param, cpuWidth, wqDepth, mshrCnt, waitCnt, s"rwcache_matrix_$idx", ctxW)
    }
  }

  "ReadWriteCache through BmbDownSizerBridge (256b -> 64b mem)" should "pass multi-MSHR OOO reads, masked writes, and random stress" in {
    val param = CacheParam(sizeBytes = 512, lineBytes = 32, ways = 2, mshrCount = 4, waitCount = 8)
    val cpuParam = makeCpuParam(dataWidth = 256, sourceCount = 8, contextWidth = 0)
    val narrowMemWidth = 64

    class DownsizedReadWriteCache extends Component {
      val cache = new ReadWriteCache(param, cpuParam, writeQueueDepth = 8)
      val downsizedMem = cache.io.mem.resize(narrowMemWidth)
      val io = new Bundle {
        val cpu = slave(Bmb(cpuParam))
        val mem = master(Bmb(downsizedMem.p))
        val invalidate = slave(Event)
      }
      cache.io.cpu << io.cpu
      io.mem << downsizedMem
      cache.io.invalidate << io.invalidate
    }

    SimConfig.compile(new DownsizedReadWriteCache).doSim("rwcache_downsizer_256_to_64") { dut =>
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      initInputs(dut.io.cpu, dut.io.invalidate)

      val backing = new ByteMem
      val golden = new ByteMem
      val stats = new MemStats
      val beatBytes = 32
      val fullMask = (BigInt(1) << beatBytes) - 1
      attachBmbMonitors(
        dut.io.cpu,
        dut.io.mem,
        param.lineBytes,
        cd,
        backing,
        stats,
        timing = BmbSimResponder.Timing.Random(responseDelay = 1 to 6, interBeatDelay = 0 to 2, cmdReadyProb = 0.6, seed = 123)
      )
      cd.waitSampling(2)

      val rng = new Random(9001)
      val reqs = Seq(
        Req(isWrite = true, addr = 0x0040, data = BigInt(256, rng), mask = fullMask),
        Req(isWrite = false, addr = 0x0040),
        Req(isWrite = true, addr = 0x0040, data = BigInt(256, rng), mask = BigInt(0)),
        Req(isWrite = false, addr = 0x0040)
      ) ++ (0 until 200).map { i =>
        val line = rng.nextInt(24)
        val isWrite = rng.nextInt(3) == 0
        Req(
          isWrite = isWrite,
          addr = line * 32,
          data = BigInt(256, rng),
          mask = if (i % 17 == 0) BigInt(0) else BigInt(beatBytes, rng)
        )
      }

      runStream(dut.io.cpu, cd, reqs, golden, randomRspStall = true, seed = 42)
      waitWritesDrained(cd, stats, reqs.count(_.isWrite))
      stats.rawViolation shouldBe None
      stats.stabilityViolation shouldBe None
      for (addr <- golden.snapshotKeys) {
        backing.readByte(addr) shouldBe golden.readByte(addr)
      }
    }
  }

  for (
    (desc, param, cpuWidth) <- Seq(
      ("burstLen=1 (256b)", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 1), 256),
      ("burstLen=4 (64b)", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 1), 64)
    )
  ) {
    s"ReadWriteCache ($desc)" should "keep victim store hits and concurrent refills coherent across all cycle offsets" in {
      val cpuParam = makeCpuParam(dataWidth = cpuWidth, sourceCount = 4, contextWidth = 4)
      val beatBytes = cpuWidth / 8
      val fullMask = (BigInt(1) << beatBytes) - 1
      val setStride = param.sets * param.lineBytes
      val lineY = 0x0000
      val lineX = setStride

      SimConfig
        .compile(new ReadWriteCache(param.copy(mshrCount = 2, waitCount = 4), cpuParam, writeQueueDepth = 4))
        .doSim(s"rwcache_victim_store_refill_race_$cpuWidth") { dut =>
          val cd = dut.clockDomain
          cd.forkStimulus(10)
          initInputs(dut.io.cpu, dut.io.invalidate)

          val backing = new ByteMem
          val stats = new MemStats
          attachBmbMonitors(
            dut.io.cpu,
            dut.io.mem,
            param.lineBytes,
            cd,
            backing,
            stats,
            timing = BmbSimResponder.Timing.Fixed(responseDelay = 8, interBeatDelay = 0)
          )
          cd.waitSampling(2)

          var expectedWrites = 0
          for (delay <- 0 to 14) {
            val valY0 = BigInt(0x11110000L + delay)
            val valY1 = BigInt(0x22220000L + delay)
            val valX = BigInt(0x33330000L + delay)
            doInvalidate(dut.io.invalidate, cd)
            backing.writeBeat(lineY, beatBytes, valY0, fullMask)
            backing.writeBeat(lineX, beatBytes, valX, fullMask)

            // Warm lineY into the only way of set 0
            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineY, source = 0, ctx = 1))._1 shouldBe valY0

            // Issue read miss to lineX (maps to same set 0 / victim way 0)
            driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = lineX, ctx = 2), src = 0)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false

            var gotX = false
            var gotY = false
            def checkRsp(): Unit = {
              if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                dut.io.cpu.rsp.source.toInt match {
                  case 0 =>
                    dut.io.cpu.rsp.data.toBigInt shouldBe valX
                    gotX = true
                  case 1 =>
                    gotY = true
                  case other =>
                    fail(s"Unexpected response source $other at delay=$delay")
                }
              }
            }

            // Wait `delay` cycles so store to victim lineY collides before, on, and after refill beat 0
            for (_ <- 0 until delay) {
              cd.waitSampling()
              checkRsp()
            }

            driveCpuCmd(dut.io.cpu, Req(isWrite = true, addr = lineY, data = valY1, mask = fullMask, ctx = 3), src = 1)
            var accepted = false
            while (!accepted) {
              cd.waitSampling()
              checkRsp()
              if (dut.io.cpu.cmd.ready.toBoolean) accepted = true
            }
            dut.io.cpu.cmd.valid #= false
            expectedWrites += 1

            var guard = 0
            while (!(gotX && gotY)) {
              assert(guard < 200, s"Timed out waiting for concurrent X/Y responses at delay=$delay")
              cd.waitSampling()
              checkRsp()
              guard += 1
            }

            waitWritesDrained(cd, stats, expectedWrites)

            // Line X in cache must remain intact (never corrupted by victim store Y1)
            val readsBeforeX = stats.readCmds
            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineX, source = 2, ctx = 4))._1 shouldBe valX
            stats.readCmds shouldBe readsBeforeX

            // Line Y must reflect the written value valY1
            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineY, source = 3, ctx = 5))._1 shouldBe valY1
          }

          stats.rawViolation shouldBe None
          stats.stabilityViolation shouldBe None
        }
    }
  }

  "ReadWriteCache" should "trip hardware assertion on duplicate in-flight BMB source" in {
    val param = CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2, mshrCount = 2, waitCount = 4)
    val cpuParam = makeCpuParam(dataWidth = 64, sourceCount = 4)
    val compiled = SimConfig.compile(new ReadWriteCache(param, cpuParam, writeQueueDepth = 4))
    intercept[Throwable] {
      compiled.doSim("rwcache_dup_source_assert") { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10)
        initInputs(dut.io.cpu, dut.io.invalidate)
        val backing = new ByteMem
        BmbSimResponder.attach(
          dut.io.mem,
          cd,
          readBeat = (a, b) => backing.readBeat(a.toInt, b),
          writeBeat = (a, b, d, m) => backing.writeBeat(a.toInt, b, d, m),
          timing = BmbSimResponder.Timing.Fixed(responseDelay = 16)
        )
        cd.waitSampling(2)
        // Issue two back-to-back misses using the exact same BMB source=1
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = 0x0000), src = 1)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = 0x0020), src = 1)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSampling(5)
      }
    }
  }
}
