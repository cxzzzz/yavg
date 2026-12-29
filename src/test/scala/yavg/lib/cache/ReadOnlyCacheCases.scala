package yavg.lib.cache

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib.Event
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}

import yavg.rtl.lib.cache.{CacheParam, ReadOnlyCache}
import yavg.test.runner.BmbSimResponder

class ReadOnlyCacheCases extends AnyFlatSpec with Matchers {

  private case class ExpectedRsp(data: Long, ctx: Int, seq: Int)

  private class MemStats {
    var readCmds: Int = 0
    var inflightReads: Int = 0
    var maxInflightReads: Int = 0
    var stabilityViolation: Option[String] = None
  }

  private def makeCpuParam(addrWidth: Int = 16, sourceCount: Int = 16, contextWidth: Int = 4): BmbParameter =
    BmbAccessParameter(
      addressWidth = addrWidth,
      dataWidth = 32
    ).addSources(
      sourceCount,
      BmbSourceParameter(
        contextWidth = contextWidth,
        lengthWidth = log2Up(4),
        canRead = true,
        canWrite = false,
        canMask = false,
        maximumPendingTransaction = 1
      )
    ).toBmbParameter()

  private def readWordFromMem(mem: mutable.Map[Int, Long], addr: Int): Long =
    mem.getOrElse(addr, ((addr.toLong & 0xffffL) << 16) | ((addr.toLong ^ 0x5a5aL) & 0xffffL))

  private def readBeatFromMem(mem: mutable.Map[Int, Long], baseAddr: Int, beatBytes: Int): BigInt = {
    var acc = BigInt(0)
    for (w <- 0 until (beatBytes / 4)) {
      val word = BigInt(readWordFromMem(mem, baseAddr + w * 4) & 0xffffffffL)
      acc |= (word << (w * 32))
    }
    acc
  }

  private def attachMem(
      dut: ReadOnlyCache,
      backingMem: mutable.Map[Int, Long],
      stats: MemStats
  ): BmbSimResponder.Handle = {
    val handle = BmbSimResponder.attach(
      bus = dut.io.mem,
      cd = dut.clockDomain,
      readBeat = (addr, bytes) => readBeatFromMem(backingMem, addr.toInt, bytes)
    )

    // Monitors io.mem read concurrency + valid&&!ready payload stability on io.mem.cmd and io.cpu.rsp.
    fork {
      val cd = dut.clockDomain
      val mem = dut.io.mem
      val cpu = dut.io.cpu
      val memHasCtx = mem.p.access.contextWidth > 0
      val cpuHasSrc = cpu.p.access.sourceWidth > 0
      val cpuHasCtx = cpu.p.access.contextWidth > 0
      var prevMemCmd: Option[(Long, Int, Int, Boolean)] = None
      var prevCpuRsp: Option[(Int, Long, Int, Int, Boolean)] = None

      while (true) {
        cd.waitSampling()

        if (mem.cmd.valid.toBoolean) {
          val cur = (
            mem.cmd.address.toLong,
            if (mem.p.access.lengthWidth > 0) mem.cmd.length.toInt else 0,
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

        if (cpu.rsp.valid.toBoolean) {
          val cur = (
            cpu.rsp.opcode.toInt,
            cpu.rsp.data.toLong & 0xffffffffL,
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
          stats.readCmds += 1
          stats.inflightReads += 1
          if (stats.inflightReads > stats.maxInflightReads) stats.maxInflightReads = stats.inflightReads
        }
        if (mem.rsp.valid.toBoolean && mem.rsp.ready.toBoolean && mem.rsp.last.toBoolean) {
          stats.inflightReads -= 1
        }
      }
    }

    handle
  }

  private def driveCpuCmd(dut: ReadOnlyCache, addr: Int, source: Int, ctx: Int): Unit = {
    dut.io.cpu.cmd.valid #= true
    dut.io.cpu.cmd.last #= true
    dut.io.cpu.cmd.opcode #= Bmb.Cmd.Opcode.READ
    dut.io.cpu.cmd.address #= addr
    dut.io.cpu.cmd.length #= 3
    if (dut.cpuParam.access.sourceWidth > 0) dut.io.cpu.cmd.source #= source
    if (dut.cpuParam.access.contextWidth > 0) dut.io.cpu.cmd.context #= ctx
  }

  private def initInputs(dut: ReadOnlyCache): Unit = {
    driveCpuCmd(dut, addr = 0, source = 0, ctx = 0)
    dut.io.cpu.cmd.valid #= false
    dut.io.cpu.rsp.ready #= true
    dut.io.invalidate.valid #= false
  }

  private def doInvalidate(inv: Event, cd: ClockDomain): Unit = {
    inv.valid #= true
    cd.waitSamplingWhere(inv.ready.toBoolean)
    inv.valid #= false
  }

  private def issueSingle(dut: ReadOnlyCache, addr: Int, source: Int, ctx: Int = 0): (Long, Int, Int) = {
    val cd = dut.clockDomain
    driveCpuCmd(dut, addr, source, ctx)
    cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
    dut.io.cpu.cmd.valid #= false
    cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
    assert(dut.io.cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && dut.io.cpu.rsp.last.toBoolean)
    val gotSrc = if (dut.cpuParam.access.sourceWidth > 0) dut.io.cpu.rsp.source.toInt else 0
    val gotCtx = if (dut.cpuParam.access.contextWidth > 0) dut.io.cpu.rsp.context.toInt else 0
    (dut.io.cpu.rsp.data.toLong & 0xffffffffL, gotSrc, gotCtx)
  }

  private case class StreamResult(cycles: Int, rspSeqOrder: Seq[Int])

  /** Multi-source OOO BMB stream driver enforcing <= 1 in-flight transaction per source. */
  private def runStream(
      dut: ReadOnlyCache,
      reqs: Seq[(Int, Int, Int)], // (addr, src or <0 for auto, ctx)
      backingMem: mutable.Map[Int, Long],
      randomRspStall: Boolean = false,
      seed: Int = 7
  ): StreamResult = {
    val cd = dut.clockDomain
    val rng = new Random(seed)
    val sourceCount = 1 << dut.cpuParam.access.sourceWidth
    val hasSrc = dut.cpuParam.access.sourceWidth > 0
    val hasCtx = dut.cpuParam.access.contextWidth > 0
    val inflight = mutable.Map[Int, ExpectedRsp]()
    val rspOrder = mutable.ArrayBuffer[Int]()
    var cycles = 0

    val rspThread = fork {
      var received = 0
      while (received < reqs.size) {
        dut.io.cpu.rsp.ready #= (if (randomRspStall) rng.nextInt(3) != 0 else true)
        cd.waitSampling()
        cycles += 1
        if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
          val gotData = dut.io.cpu.rsp.data.toLong & 0xffffffffL
          val gotSrc = if (hasSrc) dut.io.cpu.rsp.source.toInt else 0
          val gotCtx = if (hasCtx) dut.io.cpu.rsp.context.toInt else 0
          assert(
            dut.io.cpu.rsp.opcode.toInt == Bmb.Rsp.Opcode.SUCCESS && dut.io.cpu.rsp.last.toBoolean,
            s"Bad BMB rsp status/last at rsp #$received"
          )
          val exp = inflight
            .remove(gotSrc)
            .getOrElse(throw new AssertionError(s"Unexpected response for idle source $gotSrc"))
          assert(
            gotData == exp.data && gotCtx == exp.ctx,
            f"Mismatch at seq=${exp.seq} (src=$gotSrc): got (0x$gotData%08x, ctx=$gotCtx), expected (0x${exp.data}%08x, ctx=${exp.ctx})"
          )
          rspOrder += exp.seq
          received += 1
        }
      }
      dut.io.cpu.rsp.ready #= true
    }

    var nextAutoSrc = 0
    for (((addr, reqSrc, ctx), idx) <- reqs.zipWithIndex) {
      val src =
        if (!hasSrc) {
          while (inflight.nonEmpty) {
            dut.io.cpu.cmd.valid #= false
            cd.waitSampling()
          }
          0
        } else if (reqSrc >= 0) {
          while (inflight.contains(reqSrc)) {
            dut.io.cpu.cmd.valid #= false
            cd.waitSampling()
          }
          reqSrc
        } else {
          while (inflight.size >= sourceCount) {
            dut.io.cpu.cmd.valid #= false
            cd.waitSampling()
          }
          while (inflight.contains(nextAutoSrc)) {
            nextAutoSrc = (nextAutoSrc + 1) % sourceCount
          }
          val chosen = nextAutoSrc
          nextAutoSrc = (nextAutoSrc + 1) % sourceCount
          chosen
        }

      inflight(src) = ExpectedRsp(readWordFromMem(backingMem, addr), if (hasCtx) ctx else 0, idx)
      driveCpuCmd(dut, addr, src, ctx)
      cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
    }
    dut.io.cpu.cmd.valid #= false
    rspThread.join()
    StreamResult(cycles, rspOrder.toSeq)
  }

  private def verifyCacheConfig(
      param: CacheParam,
      memDataWidth: Int,
      mshrCount: Int,
      waitCount: Int,
      simName: String,
      cpuParam: BmbParameter = makeCpuParam()
  ): Unit = {
    val wordsPerLine = param.lineBytes / 4
    val burstLen = param.lineBits / memDataWidth
    val setStride = param.sets * param.lineBytes
    val hasSrc = cpuParam.access.sourceWidth > 0
    val hasCtx = cpuParam.access.contextWidth > 0

    SimConfig
      .compile(
        new ReadOnlyCache(
          param.copy(mshrCount = mshrCount, waitCount = waitCount),
          cpuParam,
          memDataWidth = memDataWidth
        )
      )
      .doSim(simName) { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10)
        initInputs(dut)
        val mem = mutable.Map[Int, Long]()
        val stats = new MemStats
        val resp = attachMem(dut, mem, stats)
        cd.waitSampling(2)

        // 1. Hit throughput & associativity capacity contract (all derived from param)
        val coldWord = (wordsPerLine - 1) * 4
        val (d0, s0, c0) = issueSingle(dut, coldWord, source = 3, ctx = 0xa)
        d0 shouldBe readWordFromMem(mem, coldWord)
        s0 shouldBe (if (hasSrc) 3 else 0)
        c0 shouldBe (if (hasCtx) 0xa else 0)
        resp.cmdCount shouldBe 1
        resp.lastCmdLength shouldBe (param.lineBytes - 1)

        val fullLineReqs = (0 until wordsPerLine).map(w => (w * 4, w & 0xf, (w ^ 5) & 0xf))
        val hitRes = runStream(dut, fullLineReqs, mem)
        resp.cmdCount shouldBe 1
        if (mshrCount >= 2 && param.ways >= 2) {
          hitRes.cycles should be <= (wordsPerLine + 3)
        }

        for (w <- 1 until param.ways) {
          val addr = w * setStride + ((w * 4) % param.lineBytes)
          issueSingle(dut, addr, w & 0xf, (w + 3) & 0xf)._1 shouldBe readWordFromMem(mem, addr)
        }
        resp.cmdCount shouldBe param.ways

        for (w <- 0 until param.ways) {
          val addr = w * setStride + (((w + 1) * 4) % param.lineBytes)
          issueSingle(dut, addr, w & 0xf, (w + 7) & 0xf)._1 shouldBe readWordFromMem(mem, addr)
        }
        resp.cmdCount shouldBe param.ways

        val evictAddr = param.ways * setStride + 4
        issueSingle(dut, evictAddr, 9, 5)._1 shouldBe readWordFromMem(mem, evictAddr)
        resp.cmdCount shouldBe (param.ways + 1)

        // 2. Non-blocking Hit-under-Miss when MSHR table is not full (warm Hit MUST overtake slow cold Miss)
        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 20)
          doInvalidate(dut.io.invalidate, cd)
          val warmAddr = 0x0100
          val coldAddr = 0x0120
          issueSingle(dut, warmAddr, source = 0, ctx = 1)._1 shouldBe readWordFromMem(mem, warmAddr)
          val humRes = runStream(dut, Seq((coldAddr, 1, 2), (warmAddr, 2, 3)), mem)
          humRes.rspSeqOrder shouldBe Seq(1, 0)
        }

        // 3. Miss-under-Miss (MLP >= 2)
        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 20)
          doInvalidate(dut.io.invalidate, cd)
          stats.maxInflightReads = 0
          val numConcurrent = mshrCount min param.sets
          val mumReqs = (0 until numConcurrent).map(i => (0x0180 + i * param.lineBytes, i, i & 0xf))
          runStream(dut, mumReqs, mem)
          stats.maxInflightReads should be >= 2
        }

        // 4. Secondary Miss Merging: same-word multi-waiter + multi-word + full refill/last-beat boundary sweep
        if (waitCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16)
          doInvalidate(dut.io.invalidate, cd)
          val sameWordAddr = 0x0200
          val cmdsBeforeSame = resp.cmdCount
          val sameReqs = (0 until (waitCount min 4)).map(i => (sameWordAddr, i, i + 1))
          runStream(dut, sameReqs, mem, randomRspStall = true, seed = 29)
          resp.cmdCount shouldBe (cmdsBeforeSame + 1)

          doInvalidate(dut.io.invalidate, cd)
          val mergeBase = 0x0240
          val cmdsBefore = resp.cmdCount
          val mergeReqs = (0 until (waitCount min 4)).map(i => (mergeBase + ((i * 4) % param.lineBytes), i, i + 1))
          runStream(dut, mergeReqs, mem)
          resp.cmdCount shouldBe (cmdsBefore + 1)

          // Sweep secondary miss arrival across mid-refill & exact last-beat completion boundary
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 6, interBeatDelay = 1)
          val maxSweepDelay = 6 + burstLen * 2 + 6
          for (secDelay <- 0 to maxSweepDelay) {
            doInvalidate(dut.io.invalidate, cd)
            val secBase = 0x0280
            val exp0 = readWordFromMem(mem, secBase)
            val cmdsBeforeSweep = resp.cmdCount
            val got = mutable.Map[Int, Long]()
            val watch = fork {
              while (got.size < 2) {
                cd.waitSampling()
                if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                  got(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toLong & 0xffffffffL
                }
              }
            }
            driveCpuCmd(dut, secBase, source = 0, ctx = 1)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false
            if (secDelay > 0) cd.waitSampling(secDelay)
            driveCpuCmd(dut, secBase, source = 1, ctx = 2)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false
            watch.join()
            got(0) shouldBe exp0
            got(1) shouldBe exp0
            resp.cmdCount shouldBe (cmdsBeforeSweep + 1)
          }
        }

        // 5. Same-set concurrent misses (verifies reservedWays avoids victimWay collision)
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12, interBeatDelay = 1)
        doInvalidate(dut.io.invalidate, cd)
        val sameSetReqs = (0 until param.ways).map(w => (w * setStride + ((w * 4) % param.lineBytes), w & 0xf, w & 0xf))
        runStream(dut, sameSetReqs, mem)
        val cmdsAfterSameSet = resp.cmdCount
        for (w <- 0 until param.ways) {
          val addr = w * setStride + ((w * 4) % param.lineBytes)
          issueSingle(dut, addr, w & 0xf, 0)._1 shouldBe readWordFromMem(mem, addr)
        }
        resp.cmdCount shouldBe cmdsAfterSameSet

        val extraSetAddr = param.ways * setStride + ((param.ways * 4) % param.lineBytes)
        issueSingle(dut, extraSetAddr, 0, 0)._1 shouldBe readWordFromMem(mem, extraSetAddr)
        resp.cmdCount shouldBe (cmdsAfterSameSet + 1)
        issueSingle(dut, extraSetAddr, 1, 0)._1 shouldBe readWordFromMem(mem, extraSetAddr)
        resp.cmdCount shouldBe (cmdsAfterSameSet + 1)

        // 6. Drain-before-Invalidate: in-flight MSHR drains & replays old data while new cmd is held off until invalidate fires
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 16)
        doInvalidate(dut.io.invalidate, cd)
        val drainAddr = 0x0300
        mem(drainAddr) = 0x11112222L
        val drainGot = mutable.Map[Int, Long]()
        val drainWatch = fork {
          while (drainGot.size < 2) {
            cd.waitSampling()
            if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
              drainGot(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toLong & 0xffffffffL
            }
          }
        }
        val readsBeforeDrain = stats.readCmds
        driveCpuCmd(dut, drainAddr, source = 0, ctx = 1)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSamplingWhere(stats.readCmds > readsBeforeDrain)
        mem(drainAddr) = 0x33334444L
        // Assert invalidate while R1 is in flight and simultaneously present R2 on io.cpu.cmd
        dut.io.invalidate.valid #= true
        driveCpuCmd(dut, drainAddr, source = 1, ctx = 2)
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
        drainGot(0) shouldBe 0x11112222L
        drainGot(1) shouldBe 0x33334444L

        // 7. Random OOO multi-source stress with inter-beat burst bubbles + bidirectional backpressure
        resp.timing = BmbSimResponder.Timing.Random(
          responseDelay = 1 to 8, interBeatDelay = 0 to 2, cmdReadyProb = 0.5
        )
        val rng = new Random(1000 + param.ways * 31 + memDataWidth + mshrCount * 13)
        val totalLines = 2 * param.ways * param.sets
        val stressReqs = (0 until 200).map { i =>
          val line = rng.nextInt(totalLines)
          val word = rng.nextInt(wordsPerLine)
          (line * param.lineBytes + word * 4, -1, (i * 3) & 0xf)
        }
        runStream(dut, stressReqs, mem, randomRspStall = true, seed = 55)

        // 8. Black-box delay-sweep Event invalidate + multi-MSHR in-flight drain-before-invalidate
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 3)
        val sweepAddr = 0x0040
        var delay = 0
        var maxObservedLatency = 0
        var keepSweeping = true
        while (keepSweeping) {
          doInvalidate(dut.io.invalidate, cd)
          val oldVal = 0x10000000L | delay
          val newVal = 0x20000000L | delay
          mem(sweepAddr) = oldVal

          var rspDone = false
          var invDone = false
          var rspData = 0L
          var elapsed = 0

          driveCpuCmd(dut, sweepAddr, delay & 0xf, (delay + 1) & 0xf)
          cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
          dut.io.cpu.cmd.valid #= false

          while (!rspDone || !invDone) {
            if (!invDone && elapsed >= delay) {
              mem(sweepAddr) = newVal
              dut.io.invalidate.valid #= true
            }
            cd.waitSampling()
            elapsed += 1
            if (!rspDone && dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
              rspDone = true
              rspData = dut.io.cpu.rsp.data.toLong & 0xffffffffL
              if (elapsed > maxObservedLatency) maxObservedLatency = elapsed
            }
            if (!invDone && dut.io.invalidate.valid.toBoolean && dut.io.invalidate.ready.toBoolean) {
              invDone = true
              dut.io.invalidate.valid #= false
            }
          }

          assert(rspData == oldVal || rspData == newVal, f"delay=$delay: unexpected rsp 0x$rspData%08x")
          issueSingle(dut, sweepAddr, 0xf, 0)._1 shouldBe newVal

          delay += 1
          if (delay > maxObservedLatency + 2) keepSweeping = false
        }

        if (mshrCount >= 2) {
          resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12)
          doInvalidate(dut.io.invalidate, cd)
          val addrs = (0 until (mshrCount min param.sets)).map(i => 0x0400 + i * param.lineBytes)
          val oldVals = addrs.zipWithIndex.map { case (a, i) =>
            val v = 0x50000000L + i
            mem(a) = v
            v
          }
          val newVals = addrs.zipWithIndex.map { case (_, i) => 0x60000000L + i }

          val got = mutable.Map[Int, Long]()
          val watch = fork {
            while (got.size < addrs.size) {
              cd.waitSampling()
              if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                got(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toLong & 0xffffffffL
              }
            }
          }
          for ((a, i) <- addrs.zipWithIndex) {
            driveCpuCmd(dut, a, source = i, ctx = i)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
          }
          dut.io.cpu.cmd.valid #= false
          cd.waitSampling(2)
          for ((a, v) <- addrs.zip(newVals)) mem(a) = v
          doInvalidate(dut.io.invalidate, cd)
          watch.join()

          for (i <- addrs.indices) {
            assert(got(i) == oldVals(i) || got(i) == newVals(i))
            issueSingle(dut, addrs(i), 0xf, 0)._1 shouldBe newVals(i)
          }
        }

        // 9. Black-box Event invalidate while a cached HIT is backpressured at cpu.rsp
        val bpAddr = 0x0080
        mem(bpAddr) = 0xaaaa1111L
        doInvalidate(dut.io.invalidate, cd)
        issueSingle(dut, bpAddr, 1, 2)._1 shouldBe 0xaaaa1111L

        mem(bpAddr) = 0xbbbb2222L
        dut.io.cpu.rsp.ready #= false
        driveCpuCmd(dut, bpAddr, source = 2, ctx = 4)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
        doInvalidate(dut.io.invalidate, cd)
        dut.io.cpu.rsp.ready #= true
        cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
        dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
        dut.io.cpu.rsp.last.toBoolean shouldBe true
        (dut.io.cpu.rsp.data.toLong & 0xffffffffL) shouldBe 0xaaaa1111L
        issueSingle(dut, bpAddr, 3, 6)._1 shouldBe 0xbbbb2222L

        stats.stabilityViolation shouldBe None
      }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int, Int, Int, BmbParameter)] = Seq(
    ("2-way, 32-bit mem (mshr=2/wait=4)", CacheParam(256, 32, 2), 32, 2, 4, makeCpuParam()),
    ("4-way, 64-bit mem (mshr=4/wait=8)", CacheParam(512, 32, 4), 64, 4, 8, makeCpuParam()),
    ("2-way, 256-bit mem (burstLen=1, mshr=2/wait=4, ctx=0)", CacheParam(256, 32, 2), 256, 2, 4, makeCpuParam(contextWidth = 0)),
    ("1-way, 64-bit mem (single-MSHR mshr=1/wait=3)", CacheParam(128, 32, 1), 64, 1, 3, makeCpuParam())
  )

  for (((desc, param, memWidth, mshrCnt, waitCnt, cpuParam), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadOnlyCache ($desc)" should "pass non-blocking MSHR, hit-under-miss, secondary merge, stability, and invalidate sweep" in {
      verifyCacheConfig(param, memWidth, mshrCnt, waitCnt, s"icache_matrix_$idx", cpuParam)
    }
  }

  "ReadOnlyCache" should "trip hardware assertion on duplicate in-flight BMB source" in {
    val param = CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2, mshrCount = 2, waitCount = 4)
    val cpuParam = makeCpuParam(sourceCount = 4)
    val compiled = SimConfig.compile(new ReadOnlyCache(param, cpuParam, memDataWidth = 64))
    intercept[Throwable] {
      compiled.doSim("icache_dup_source_assert") { dut =>
        val cd = dut.clockDomain
        cd.forkStimulus(10)
        initInputs(dut)
        val mem = mutable.Map[Int, Long]()
        BmbSimResponder.attach(
          dut.io.mem,
          cd,
          readBeat = (a, b) => readBeatFromMem(mem, a.toInt, b),
          timing = BmbSimResponder.Timing.Fixed(responseDelay = 16)
        )
        cd.waitSampling(2)
        driveCpuCmd(dut, addr = 0x0000, source = 1, ctx = 0)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        driveCpuCmd(dut, addr = 0x0020, source = 1, ctx = 1)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
        dut.io.cpu.cmd.valid #= false
        cd.waitSampling(5)
      }
    }
  }
}
