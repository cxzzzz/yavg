package yavg.lib.cache

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core.sim._
import spinal.lib.bus.bmb.Bmb

import yavg.lib.cache.CacheTestHarness._
import yavg.rtl.lib.cache.{CacheParam, ReadOnlyCache}
import yavg.test.runner.BmbSimResponder

class ReadOnlyCacheCases extends AnyFlatSpec with Matchers {

  private def verifyConfig(param: CacheParam, memDataWidth: Int, ctxWidth: Int, simName: String): Unit = {
    val cpuParam = makeCpuParam(dataWidth = 32, canWrite = false, sourceCount = 16, contextWidth = ctxWidth)
    val wordsPerLine = param.lineBytes / 4
    val burstLen = param.lineBits / memDataWidth
    val setStride = param.sets * param.lineBytes
    val fullMask = BigInt(0xf)

    SimConfig.compile(new ReadOnlyCache(param, cpuParam, memDataWidth = memDataWidth)).doSim(simName) { dut =>
      SimTimeout(200000)
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      initInputs(dut.io.cpu, dut.io.invalidate)
      val backing = new ByteMem
      val stats = new MemStats
      val resp = attachBmbMonitors(dut.io.cpu, dut.io.mem, param.lineBytes, cd, backing, stats)
      cd.waitSampling(2)

      // 1. Cold fill -> full-line hits + associativity capacity (verifies cache actually caches).
      val coldWord = (wordsPerLine - 1) * 4
      val (d0, s0, c0) = issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = coldWord, source = 3, ctx = 0xa))
      d0 shouldBe backing.readBeat(coldWord, 4)
      s0 shouldBe 3
      c0 shouldBe (if (ctxWidth > 0) 0xa else 0)
      stats.readCmds shouldBe 1

      val fullLineReqs = (0 until wordsPerLine).map(w => Req(isWrite = false, addr = w * 4, source = w & 0xf, ctx = w & 0xf))
      runStream(dut.io.cpu, cd, fullLineReqs, backing)
      stats.readCmds shouldBe 1

      for (w <- 1 until param.ways) {
        val addr = w * setStride + ((w * 4) % param.lineBytes)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addr, source = w & 0xf))._1 shouldBe backing.readBeat(addr, 4)
      }
      for (w <- 0 until param.ways) {
        val addr = w * setStride + (((w + 1) * 4) % param.lineBytes)
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = addr, source = w & 0xf))._1 shouldBe backing.readBeat(addr, 4)
      }
      stats.readCmds shouldBe param.ways

      // 2. Secondary miss merging (same-word + multi-word + tail-beat boundary sweep).
      if (param.waitCount >= 2) {
        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 14)
        doInvalidate(dut.io.invalidate, cd)
        val readsBefore = stats.readCmds
        val mergeCount = param.waitCount min 4
        val mergeReqs = (0 until mergeCount).map { i =>
          val off = if (i < 2) 0 else (i * 4) % param.lineBytes
          Req(isWrite = false, addr = 0x0200 + off, source = i, ctx = (i + 1) & 0xf)
        }
        runStream(dut.io.cpu, cd, mergeReqs, backing, randomRspStall = true, seed = 29)
        stats.readCmds shouldBe (readsBefore + 1)

        resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 6, interBeatDelay = 1)
        sweepSecondaryMissTail(dut.io.cpu, dut.io.invalidate, cd, stats, backing, 0x0280, maxDelay = 6 + burstLen * 2 + 4)
      }

      // 3. Drain-before-invalidate with multiple in-flight MSHRs + backpressured HIT during invalidate.
      resp.timing = BmbSimResponder.Timing.Fixed(responseDelay = 12)
      doInvalidate(dut.io.invalidate, cd)
      val invAddrs = (0 until (param.mshrCount min param.sets)).map(i => 0x0400 + i * param.lineBytes)
      val oldVals = invAddrs.zipWithIndex.map { case (a, i) =>
        val v = BigInt(0x50000000L + i)
        backing.writeBeat(a, 4, v, fullMask)
        v
      }
      val newVals = invAddrs.indices.map(i => BigInt(0x60000000L + i))
      val invGot = mutable.Map[Int, BigInt]()
      val watch = fork {
        while (invGot.size < invAddrs.size) {
          cd.waitSampling()
          if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
            invGot(dut.io.cpu.rsp.source.toInt) = dut.io.cpu.rsp.data.toBigInt
          }
        }
      }
      for ((a, i) <- invAddrs.zipWithIndex) {
        driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = a, ctx = i), src = i)
        cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      }
      dut.io.cpu.cmd.valid #= false
      cd.waitSampling(2)
      for ((a, v) <- invAddrs.zip(newVals)) backing.writeBeat(a, 4, v, fullMask)
      doInvalidate(dut.io.invalidate, cd)
      watch.join()
      for (i <- invAddrs.indices) {
        assert(invGot(i) == oldVals(i) || invGot(i) == newVals(i))
        issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = invAddrs(i), source = 0xf))._1 shouldBe newVals(i)
      }

      val bpAddr = 0x0080
      backing.writeBeat(bpAddr, 4, BigInt(0xaaaa1111L), fullMask)
      doInvalidate(dut.io.invalidate, cd)
      issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 1))._1 shouldBe BigInt(0xaaaa1111L)
      backing.writeBeat(bpAddr, 4, BigInt(0xbbbb2222L), fullMask)
      dut.io.cpu.rsp.ready #= false
      driveCpuCmd(dut.io.cpu, Req(isWrite = false, addr = bpAddr, ctx = 4), src = 2)
      cd.waitSamplingWhere(dut.io.cpu.cmd.ready.toBoolean)
      dut.io.cpu.cmd.valid #= false
      cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
      doInvalidate(dut.io.invalidate, cd)
      dut.io.cpu.rsp.ready #= true
      cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
      dut.io.cpu.rsp.opcode.toInt shouldBe Bmb.Rsp.Opcode.SUCCESS
      dut.io.cpu.rsp.data.toBigInt shouldBe BigInt(0xaaaa1111L)
      issueSingle(dut.io.cpu, cd, Req(isWrite = false, addr = bpAddr, source = 3))._1 shouldBe BigInt(0xbbbb2222L)

      // 4. Random multi-source OOO stress with burst bubbles and bidirectional backpressure.
      resp.timing = BmbSimResponder.Timing.Random(responseDelay = 1 to 8, interBeatDelay = 0 to 2, cmdReadyProb = 0.5)
      val rng = new Random(1000 + param.ways * 31 + memDataWidth + param.mshrCount * 13)
      val totalLines = 2 * param.ways * param.sets
      val stressReqs = (0 until 240).map { i =>
        val addr = rng.nextInt(totalLines) * param.lineBytes + rng.nextInt(wordsPerLine) * 4
        Req(isWrite = false, addr = addr, ctx = (i * 3) & 0xf)
      }
      runStream(dut.io.cpu, cd, stressReqs, backing, randomRspStall = true, seed = 55)

      stats.stabilityViolation shouldBe None
    }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int, Int)] = Seq(
    ("2-way, 64b mem, ctx=0 (prod)", CacheParam(256, 32, 2, mshrCount = 2, waitCount = 4), 64, 0),
    ("2-way, 256b mem, burstLen=1, ctx=4", CacheParam(256, 32, 2, mshrCount = 4, waitCount = 8), 256, 4),
    ("1-way, 64b mem, single-MSHR", CacheParam(128, 32, 1, mshrCount = 1, waitCount = 3), 64, 4)
  )

  for (((desc, param, memWidth, ctxWidth), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadOnlyCache ($desc)" should "pass black-box functional, merge, invalidate, and OOO random tests" in {
      verifyConfig(param, memWidth, ctxWidth, s"icache_matrix_$idx")
    }
  }
}
