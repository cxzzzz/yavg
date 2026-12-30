package yavg.lib.cache

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core.sim._
import spinal.lib.bus.bmb.Bmb

import yavg.lib.cache.CacheTestHarness._
import yavg.rtl.lib.cache.{CacheParam, ReadWriteCache}
import yavg.test.runner.BmbSimResponder

class ReadWriteCacheCases extends AnyFlatSpec with Matchers {

  private def verifyConfig(
      param: CacheParam,
      cpuDataWidth: Int,
      writeQueueDepth: Int,
      ctxWidth: Int,
      simName: String
  ): Unit = {
    val cpuParam = makeCpuParam(dataWidth = cpuDataWidth, canWrite = true, sourceCount = 8, contextWidth = ctxWidth)
    val beatBytes = cpuDataWidth / 8
    val beatsPerLine = param.lineBytes / beatBytes
    val setStride = param.sets * param.lineBytes
    val fullMask = (BigInt(1) << beatBytes) - 1
    val halfMask = (BigInt(1) << (beatBytes / 2 max 1)) - 1
    val upperMask = fullMask ^ halfMask

    SimConfig.compile(new ReadWriteCache(param, cpuParam, writeQueueDepth = writeQueueDepth)).doSim(simName) { dut =>
      SimTimeout(300000)
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      initInputs(dut.io.cpu, dut.io.invalidate)
      val backing = new ByteMem
      val golden = new ByteMem
      val stats = new MemStats
      val resp = attachBmbMonitors(dut.io.cpu, dut.io.mem, param.lineBytes, cd, backing, stats)
      cd.waitSampling(2)

      var expectedWrites = 0

      // 1. WT/WNA (write miss updates memory without allocating) + partial/zero-mask write hit + read hit.
      val wnaAddr = 0x0040
      val wnaVal = BigInt("1122334455667788" * (beatBytes / 8 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
      golden.writeBeat(wnaAddr, beatBytes, wnaVal, halfMask)
      issueSingle(dut.io.cpu, cd, Req(isWrite = true, addr = wnaAddr, data = wnaVal, mask = halfMask, source = 1, ctx = 3))
      expectedWrites += 1
      stats.readCmds shouldBe 0
      waitWritesDrained(cd, stats, expectedWrites)
      backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

      val (r0, s0, c0) = issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = wnaAddr, source = 2, ctx = 5))
      r0 shouldBe golden.readBeat(wnaAddr, beatBytes)
      s0 shouldBe 2
      c0 shouldBe (if (ctxWidth > 0) 5 else 0)
      stats.readCmds shouldBe 1

      val hitWriteVal = (~wnaVal) & ((BigInt(1) << cpuDataWidth) - 1)
      val hitSeq = Seq(
        Req(isWrite = true, addr = wnaAddr, data = hitWriteVal, mask = upperMask, ctx = 1),
        Req(isWrite = true, addr = wnaAddr, data = BigInt(0), mask = BigInt(0), ctx = 2),
        Req(isWrite = false, addr = wnaAddr, ctx = 3),
        Req(isWrite = false, addr = wnaAddr + (beatsPerLine - 1) * beatBytes, ctx = 4)
      )
      runStream(dut.io.cpu, cd, hitSeq, golden)
      expectedWrites += hitSeq.count(_.isWrite)
      stats.readCmds shouldBe 1
      waitWritesDrained(cd, stats, expectedWrites)
      backing.readBeat(wnaAddr, beatBytes) shouldBe golden.readBeat(wnaAddr, beatBytes)

      // 2. Secondary miss merging + tail-beat boundary sweep + Write WAR against active MSHR.
      if (param.waitCount >= 2) {
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 14)
        doInvalidate(dut.io.invalidate, cd)
        val readsBefore = stats.readCmds
        val mergeCount = param.waitCount min 4
        val mergeReqs = (0 until mergeCount).map { i =>
          val beat = if (i < 2) 0 else i % beatsPerLine
          Req(isWrite = false, addr = 0x0300 + beat * beatBytes, source = i, ctx = (i + 1) & 0xf)
        }
        runStream(dut.io.cpu, cd, mergeReqs, golden, randomRspStall = true, seed = 31)
        stats.readCmds shouldBe (readsBefore + 1)

        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 6, interBeatDelay = 1)
        sweepSecondaryMissTail(dut.io.cpu, dut.io.invalidate, cd, stats, golden, 0x0380, maxDelay = 6 + beatsPerLine * 2 + 4)
      }

      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 14, interBeatDelay = 1)
      doInvalidate(dut.io.invalidate, cd)
      val warAddr = 0x0400
      val warLastBeat = warAddr + (beatsPerLine - 1) * beatBytes
      val warVal = BigInt("cafebabe12345678" * (beatBytes / 8 max 1), 16) & ((BigInt(1) << cpuDataWidth) - 1)
      val warSeq =
        Seq(Req(isWrite = false, addr = warAddr, source = 0, ctx = 1)) ++
          (if (param.waitCount >= 2) Seq(Req(isWrite = false, addr = warLastBeat, source = 1, ctx = 2)) else Nil) ++
          Seq(Req(isWrite = true, addr = warLastBeat, data = warVal, mask = halfMask, source = 2, ctx = 3))
      runStream(dut.io.cpu, cd, warSeq, golden)
      expectedWrites += 1
      issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = warLastBeat, source = 3))._1 shouldBe
        golden.readBeat(warLastBeat, beatBytes)
      waitWritesDrained(cd, stats, expectedWrites)
      backing.readBeat(warLastBeat, beatBytes) shouldBe golden.readBeat(warLastBeat, beatBytes)

      // 3. Invalidate drains in-flight MSHR + posted writes, and preserves backpressured responses.
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 14)
      doInvalidate(dut.io.invalidate, cd)
      val drainWriteAddr = 0x04c0
      val drainWriteVal = BigInt(0x76543210L)
      golden.writeBeat(drainWriteAddr, beatBytes, drainWriteVal, fullMask)
      issueSingle(dut.io.cpu, cd, Req(isWrite = true, addr = drainWriteAddr, data = drainWriteVal, mask = fullMask, source = 2))
      expectedWrites += 1
      val writesBeforeInv = stats.writeRsps
      doInvalidate(dut.io.invalidate, cd)
      stats.writeRsps shouldBe expectedWrites
      assert(stats.writeRsps > writesBeforeInv, "invalidate must wait until in-flight posted write drains")
      backing.readBeat(drainWriteAddr, beatBytes) shouldBe drainWriteVal

      val bpAddr = 0x00c0
      val preVal = BigInt(0x12345678L)
      val writeVal = BigInt(0x9abcdef0L)
      backing.writeBeat(bpAddr, beatBytes, preVal, fullMask)
      golden.writeBeat(bpAddr, beatBytes, preVal, fullMask)
      doInvalidate(dut.io.invalidate, cd)
      issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 1))._1 shouldBe preVal

      dut.io.cpu.rsp.ready #= false
      driveCpuCmd(dut.io.cpu, Req(isWrite = true, addr = bpAddr, data = writeVal, mask = fullMask, ctx = 2), src = 2)
      cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      dut.io.cpu.cmd.valid #= false
      cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
      doInvalidate(dut.io.invalidate, cd)
      dut.io.cpu.rsp.ready #= true
      cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
      dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
      expectedWrites += 1
      golden.writeBeat(bpAddr, beatBytes, writeVal, fullMask)
      stats.writeRsps shouldBe expectedWrites
      backing.readBeat(bpAddr, beatBytes) shouldBe writeVal

      // 4. Randomized mixed R/W stress (including write bursts to saturate write queue) + byte-by-byte check.
      resp.timing = BmbSimResponder.Timing.Random(
        responseDelay = 1 to 10,
        interBeatDelay = 0 to 2,
        cmdReadyProb = 0.5,
        seed = 99
      )
      val rng = new Random(2000 + param.ways * 31 + cpuDataWidth + param.mshrCount * 7)
      val totalLines = 2 * param.ways * param.sets
      val burstWrites = (0 until (2 * writeQueueDepth + 4)).map { i =>
        val addr = (i % (param.sets min 4)) * param.lineBytes + (i % beatsPerLine) * beatBytes
        Req(
          isWrite = true,
          addr = addr,
          data = BigInt(cpuDataWidth, rng),
          mask = (BigInt(beatBytes, rng) | BigInt(1)) & fullMask,
          ctx = i & 0xf
        )
      }
      val mixedReqs = (0 until 320).map { i =>
        val line = rng.nextInt(totalLines)
        val beat = rng.nextInt(beatsPerLine)
        val isWrite = rng.nextInt(3) == 0
        Req(
          isWrite = isWrite,
          addr = line * param.lineBytes + beat * beatBytes,
          data = BigInt(cpuDataWidth, rng),
          mask = if (i % 19 == 0) BigInt(0) else BigInt(beatBytes, rng),
          ctx = (i * 5) & 0xf
        )
      }
      val allStress = burstWrites ++ mixedReqs
      runStream(dut.io.cpu, cd, allStress, golden, randomRspStall = true, seed = 77)
      expectedWrites += allStress.count(_.isWrite)
      waitWritesDrained(cd, stats, expectedWrites)

      for (addr <- golden.snapshotKeys) backing.readByte(addr) shouldBe golden.readByte(addr)
      // Verify same-set capacity doesn't corrupt cached lines under concurrent fills.
      doInvalidate(dut.io.invalidate, cd)
      val sameSetReqs = (0 until param.ways).map(w => Req(isWrite = false, addr = w * setStride, source = w & 0x7))
      runStream(dut.io.cpu, cd, sameSetReqs, golden)
      val readsAfterFill = stats.readCmds
      runStream(dut.io.cpu, cd, sameSetReqs, golden)
      stats.readCmds shouldBe readsAfterFill

      stats.rawViolation shouldBe None
      stats.stabilityViolation shouldBe None
    }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int, Int, Int)] = Seq(
    ("2-way, 256b, mshr=8/wait=16, ctx=0 (prod)", CacheParam(512, 32, 2, mshrCount = 8, waitCount = 16), 256, 8, 0),
    ("1-way, 64b, burstLen=4, mshr=2/wait=4", CacheParam(256, 32, 1, mshrCount = 2, waitCount = 4), 64, 4, 4),
    ("2-way, 64b, burstLen=4, single-MSHR", CacheParam(256, 32, 2, mshrCount = 1, waitCount = 3), 64, 4, 4)
  )

  for (((desc, param, cpuWidth, wqDepth, ctxW), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadWriteCache ($desc)" should "pass WT/WNA, merge/WAR, invalidate drain, and OOO random tests" in {
      verifyConfig(param, cpuWidth, wqDepth, ctxW, s"rwcache_matrix_$idx")
    }
  }

  // Targeted external coherence check for victim-line store colliding with same-set refill.
  for ((desc, cpuWidth) <- Seq(("burstLen=1 (256b)", 256), ("burstLen=4 (64b)", 64))) {
    s"ReadWriteCache ($desc)" should "keep victim store hits and concurrent refills coherent across cycle offsets" in {
      val param = CacheParam(sizeBytes = 256, lineBytes = 32, ways = 1, mshrCount = 2, waitCount = 4)
      val cpuParam = makeCpuParam(dataWidth = cpuWidth, canWrite = true, sourceCount = 4, contextWidth = 4)
      val beatBytes = cpuWidth / 8
      val fullMask = (BigInt(1) << beatBytes) - 1
      val lineY = 0x0000
      val lineX = param.sets * param.lineBytes

      SimConfig
        .compile(new ReadWriteCache(param, cpuParam, writeQueueDepth = 4))
        .doSim(s"rwcache_victim_store_refill_race_$cpuWidth") { dut =>
          SimTimeout(100000)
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
            timing = BmbSimResponder.Timing.Fixed(responseDelay = 8)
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

            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineY, source = 0))._1 shouldBe valY0
            driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = lineX, ctx = 2), src = 0)
            cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
            dut.io.cpu.cmd.valid #= false

            var gotX = false
            var gotY = false
            def pollRsp(): Unit = {
              if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
                dut.io.cpu.rsp.source.toInt match {
                  case 0 => dut.io.cpu.rsp.data.toBigInt shouldBe valX; gotX = true
                  case 1 => gotY = true
                  case s => fail(s"Unexpected response source $s at delay=$delay")
                }
              }
            }

            for (_ <- 0 until delay) { cd.waitSampling(); pollRsp() }
            driveCpuCmd(dut.io.cpu, Req(isWrite = true, addr = lineY, data = valY1, mask = fullMask, ctx = 3), src = 1)
            var accepted = false
            while (!accepted) {
              cd.waitSampling(); pollRsp()
              if (dut.io.cpu.cmd.ready.toBoolean) accepted = true
            }
            dut.io.cpu.cmd.valid #= false
            expectedWrites += 1

            while (!(gotX && gotY)) { cd.waitSampling(); pollRsp() }
            waitWritesDrained(cd, stats, expectedWrites)

            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineX, source = 2))._1 shouldBe valX
            issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = lineY, source = 3))._1 shouldBe valY1
          }

          stats.rawViolation shouldBe None
          stats.stabilityViolation shouldBe None
        }
    }
  }
}
