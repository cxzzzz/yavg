package yavg.lib.cache

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib.NoData
import yavg.rtl.lib.bus.CoreMemBusConfig
import yavg.rtl.lib.cache.{CacheParam, ReadOnlyCache}

import scala.collection.mutable
import scala.util.Random

class ReadOnlyCacheCases extends AnyFlatSpec with Matchers {

  private def makeCpuConfig(addrWidth: Int = 16, tagWidth: Int = 4) =
    CoreMemBusConfig(
      dataWidth = 32,
      addrWidth = addrWidth,
      flagsGen = NoData,
      tagGen = UInt(tagWidth bits)
    )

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

  private class MemResponder(
      dut: ReadOnlyCache[NoData, UInt],
      backingMem: mutable.Map[Int, Long],
      var outOfOrder: Boolean = false,
      var randomStall: Boolean = false,
      var fixedDelay: Int = 0,
      seed: Int = 42
  ) {
    val cd = dut.clockDomain
    val rng = new Random(seed)
    val pending = mutable.ArrayBuffer[(Long, BigInt, Long)]() // (readyCycle, data, tag)
    var memReqCount: Int = 0
    var cycle: Long = 0L

    def start(): Unit = {
      fork {
        while (true) {
          cd.waitSampling()
          cycle += 1
        }
      }
      fork {
        dut.io.mem.req.ready #= true
        while (true) {
          dut.io.mem.req.ready #= (if (randomStall) rng.nextInt(3) != 0 else true)
          cd.waitSampling()
          if (dut.io.mem.req.valid.toBoolean && dut.io.mem.req.ready.toBoolean) {
            memReqCount += 1
            val addr = dut.io.mem.req.address.toInt
            val tag = dut.io.mem.req.tag.toLong
            val beatBytes = dut.memDataWidth / 8
            val data = readBeatFromMem(backingMem, addr, beatBytes)
            val delay = if (randomStall) fixedDelay + rng.nextInt(5) else fixedDelay
            pending += ((cycle + delay, data, tag))
          }
        }
      }
      fork {
        dut.io.mem.rsp.valid #= false
        while (true) {
          val readyIdxs = pending.indices.filter(i => pending(i)._1 <= cycle)
          if (readyIdxs.nonEmpty) {
            val pickIdx = if (outOfOrder) readyIdxs(rng.nextInt(readyIdxs.size)) else readyIdxs.head
            val (_, data, tag) = pending.remove(pickIdx)
            dut.io.mem.rsp.valid #= true
            dut.io.mem.rsp.data #= data
            dut.io.mem.rsp.tag #= tag
            cd.waitSamplingWhere(dut.io.mem.rsp.ready.toBoolean)
            dut.io.mem.rsp.valid #= false
          } else {
            cd.waitSampling()
          }
        }
      }
    }
  }

  private def initInputs(dut: ReadOnlyCache[NoData, UInt]): Unit = {
    dut.io.cpu.req.valid #= false
    dut.io.cpu.req.write #= false
    dut.io.cpu.req.address #= 0
    dut.io.cpu.req.data #= 0
    dut.io.cpu.req.mask #= 0xf
    dut.io.cpu.req.tag #= 0
    dut.io.cpu.rsp.ready #= true
    dut.io.invalidate #= false
  }

  private def pulseInvalidate(dut: ReadOnlyCache[NoData, UInt]): Unit = {
    dut.io.invalidate #= true
    dut.clockDomain.waitSampling()
    dut.io.invalidate #= false
  }

  private def issueSingle(dut: ReadOnlyCache[NoData, UInt], addr: Int, tag: Int): (Long, Int) = {
    val cd = dut.clockDomain
    dut.io.cpu.req.valid #= true
    dut.io.cpu.req.address #= addr
    dut.io.cpu.req.tag #= tag
    cd.waitSamplingWhere(dut.io.cpu.req.ready.toBoolean)
    dut.io.cpu.req.valid #= false
    cd.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean)
    (dut.io.cpu.rsp.data.toLong & 0xffffffffL, dut.io.cpu.rsp.tag.toInt)
  }

  private def runStream(
      dut: ReadOnlyCache[NoData, UInt],
      reqs: Seq[(Int, Int)],
      backingMem: mutable.Map[Int, Long],
      randomRspStall: Boolean = false,
      seed: Int = 7
  ): Int = {
    val cd = dut.clockDomain
    val rng = new Random(seed)
    val expected = mutable.Queue[(Long, Int)]()
    var cycles = 0

    val rspThread = fork {
      var received = 0
      while (received < reqs.size) {
        dut.io.cpu.rsp.ready #= (if (randomRspStall) rng.nextInt(3) != 0 else true)
        cd.waitSampling()
        cycles += 1
        if (dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
          val (expData, expTag) = expected.dequeue()
          val gotData = dut.io.cpu.rsp.data.toLong & 0xffffffffL
          val gotTag = dut.io.cpu.rsp.tag.toInt
          assert(
            gotData == expData && gotTag == expTag,
            f"Mismatch at rsp #$received: got (0x$gotData%08x, tag=$gotTag), expected (0x$expData%08x, tag=$expTag)"
          )
          received += 1
        }
      }
      dut.io.cpu.rsp.ready #= true
    }

    for ((addr, tag) <- reqs) {
      expected.enqueue((readWordFromMem(backingMem, addr), tag))
      dut.io.cpu.req.valid #= true
      dut.io.cpu.req.address #= addr
      dut.io.cpu.req.tag #= tag
      cd.waitSamplingWhere(dut.io.cpu.req.ready.toBoolean)
    }
    dut.io.cpu.req.valid #= false
    rspThread.join()
    cycles
  }

  private def verifyCacheConfig(param: CacheParam, memDataWidth: Int, simName: String): Unit = {
    val wordsPerLine = param.lineBytes / 4
    val burstLen = param.lineBytes / (memDataWidth / 8)
    val setStride = param.setCount * param.lineBytes

    SimConfig.compile(new ReadOnlyCache(param, makeCpuConfig(), memDataWidth = memDataWidth)).doSim(simName) { dut =>
      dut.clockDomain.forkStimulus(10)
      initInputs(dut)
      val mem = mutable.Map[Int, Long]()
      val resp = new MemResponder(dut, mem)
      resp.start()
      dut.clockDomain.waitSampling(2)

      // 1. Hit throughput & associativity capacity contract (all derived from param)
      val coldWord = (wordsPerLine - 1) * 4
      val (d0, t0) = issueSingle(dut, coldWord, 3)
      d0 shouldBe readWordFromMem(mem, coldWord)
      t0 shouldBe 3
      resp.memReqCount shouldBe burstLen

      val fullLineReqs = (0 until wordsPerLine).map(w => (w * 4, w & 0xf))
      val hitCycles = runStream(dut, fullLineReqs, mem)
      resp.memReqCount shouldBe burstLen
      hitCycles should be <= (wordsPerLine + 2) // 1 lookup cycle + consecutive 1 inst/cycle hits

      // Fill remaining (ways - 1) lines in set 0: all ways must stay resident without eviction
      for (w <- 1 until param.ways) {
        val addr = w * setStride + ((w * 4) % param.lineBytes)
        issueSingle(dut, addr, w & 0xf)._1 shouldBe readWordFromMem(mem, addr)
      }
      resp.memReqCount shouldBe (param.ways * burstLen)

      for (w <- 0 until param.ways) {
        val addr = w * setStride + (((w + 1) * 4) % param.lineBytes)
        issueSingle(dut, addr, w & 0xf)._1 shouldBe readWordFromMem(mem, addr)
      }
      resp.memReqCount shouldBe (param.ways * burstLen)

      // (ways + 1)th distinct tag in set 0 must trigger exactly one refill
      val evictAddr = param.ways * setStride + 4
      issueSingle(dut, evictAddr, 9)._1 shouldBe readWordFromMem(mem, evictAddr)
      resp.memReqCount shouldBe ((param.ways + 1) * burstLen)

      // 2. Random stress: out-of-order mem responses + bidirectional random backpressure
      resp.outOfOrder = true
      resp.randomStall = true
      resp.fixedDelay = 1
      val rng = new Random(1000 + param.ways * 31 + memDataWidth)
      val totalLines = 2 * param.ways * param.setCount
      val stressReqs = (0 until 120).map { i =>
        val line = rng.nextInt(totalLines)
        val word = rng.nextInt(wordsPerLine)
        (line * param.lineBytes + word * 4, i & 0xf)
      }
      runStream(dut, stressReqs, mem, randomRspStall = true, seed = 55)

      // 3. Black-box delay-sweep invalidate: sweep every cycle from req.fire past rsp.fire
      resp.outOfOrder = false
      resp.randomStall = false
      resp.fixedDelay = 2
      val sweepAddr = 0x0040
      var delay = 0
      var maxObservedLatency = 0
      var keepSweeping = true
      while (keepSweeping) {
        pulseInvalidate(dut)
        val oldVal = 0x10000000L | delay
        val newVal = 0x20000000L | delay
        mem(sweepAddr) = oldVal

        var rspDone = false
        var rspData = 0L
        var elapsed = 0

        dut.io.cpu.req.valid #= true
        dut.io.cpu.req.address #= sweepAddr
        dut.io.cpu.req.tag #= (delay & 0xf)
        if (delay == 0) {
          mem(sweepAddr) = newVal
          dut.io.invalidate #= true
        }
        dut.clockDomain.waitSamplingWhere(dut.io.cpu.req.ready.toBoolean)
        dut.io.cpu.req.valid #= false
        dut.io.invalidate #= false

        while (!rspDone || elapsed < delay) {
          if (delay > 0 && elapsed == delay - 1) {
            mem(sweepAddr) = newVal
            dut.io.invalidate #= true
          }
          dut.clockDomain.waitSampling()
          dut.io.invalidate #= false
          elapsed += 1
          if (!rspDone && dut.io.cpu.rsp.valid.toBoolean && dut.io.cpu.rsp.ready.toBoolean) {
            rspDone = true
            rspData = dut.io.cpu.rsp.data.toLong & 0xffffffffL
            if (elapsed > maxObservedLatency) maxObservedLatency = elapsed
          }
        }

        // Request accepted before/on invalidate may legitimately return oldVal or newVal (never garbage)
        assert(rspData == oldVal || rspData == newVal, f"delay=$delay: unexpected rsp 0x$rspData%08x")
        // Any subsequent access after invalidate MUST observe newVal
        issueSingle(dut, sweepAddr, 0xf)._1 shouldBe newVal

        delay += 1
        if (delay > maxObservedLatency + 2) keepSweeping = false
      }

      // 4. Black-box invalidate while a cached HIT is backpressured at cpu.rsp
      val bpAddr = 0x0080
      mem(bpAddr) = 0xaaaa1111L
      pulseInvalidate(dut)
      issueSingle(dut, bpAddr, 1)._1 shouldBe 0xaaaa1111L

      mem(bpAddr) = 0xbbbb2222L
      dut.io.cpu.rsp.ready #= false
      dut.io.cpu.req.valid #= true
      dut.io.cpu.req.address #= bpAddr
      dut.io.cpu.req.tag #= 2
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.req.ready.toBoolean)
      dut.io.cpu.req.valid #= false
      dut.clockDomain.waitSamplingWhere(dut.io.cpu.rsp.valid.toBoolean)
      pulseInvalidate(dut)
      dut.io.cpu.rsp.ready #= true
      dut.clockDomain.waitSampling()
      (dut.io.cpu.rsp.data.toLong & 0xffffffffL) shouldBe 0xaaaa1111L
      issueSingle(dut, bpAddr, 3)._1 shouldBe 0xbbbb2222L
    }
  }

  private val matrixConfigs: Seq[(String, CacheParam, Int)] = Seq(
    ("1-way DM, 32-bit mem", CacheParam(sizeBytes = 128, lineBytes = 32, ways = 1), 32),
    ("2-way, 32-bit mem", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2), 32),
    ("4-way, 64-bit mem (wordsPerBeat=2, burstLen=4)", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 4), 64),
    ("2-way, 256-bit mem (burstLen=1)", CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2), 256)
  )

  for (((desc, param, memWidth), idx) <- matrixConfigs.zipWithIndex) {
    s"ReadOnlyCache ($desc)" should "pass generic throughput, OOO stress, and invalidate sweep" in {
      verifyCacheConfig(param, memWidth, s"icache_matrix_$idx")
    }
  }

  "TreePlruPolicy" should "follow exact 2-way LRU and 4-way Tree-PLRU eviction order" in {
    // 2-way exact LRU
    val p2 = CacheParam(sizeBytes = 256, lineBytes = 32, ways = 2)
    val s2 = p2.setCount * p2.lineBytes
    SimConfig.compile(new ReadOnlyCache(p2, makeCpuConfig(), memDataWidth = 32)).doSim("icache_plru_2way") { dut =>
      dut.clockDomain.forkStimulus(10)
      initInputs(dut)
      val mem = mutable.Map[Int, Long]()
      val resp = new MemResponder(dut, mem)
      resp.start()
      dut.clockDomain.waitSampling(2)

      issueSingle(dut, 0 * s2, 0)._1 shouldBe readWordFromMem(mem, 0 * s2)
      issueSingle(dut, 1 * s2, 1)._1 shouldBe readWordFromMem(mem, 1 * s2)
      // Hit way 0 so way 1 becomes LRU
      issueSingle(dut, 0 * s2 + 4, 2)._1 shouldBe readWordFromMem(mem, 0 * s2 + 4)
      resp.memReqCount shouldBe 16
      // 3rd tag must evict way 1
      issueSingle(dut, 2 * s2, 3)._1 shouldBe readWordFromMem(mem, 2 * s2)
      resp.memReqCount shouldBe 24
      // Way 0 still hits; way 1 misses
      issueSingle(dut, 0 * s2 + 8, 4)._1 shouldBe readWordFromMem(mem, 0 * s2 + 8)
      resp.memReqCount shouldBe 24
      issueSingle(dut, 1 * s2 + 8, 5)._1 shouldBe readWordFromMem(mem, 1 * s2 + 8)
      resp.memReqCount shouldBe 32
    }

    // 4-way Tree-PLRU + per-set isolation
    val p4 = CacheParam(sizeBytes = 256, lineBytes = 32, ways = 4) // 2 sets x 4 ways
    val s4 = p4.setCount * p4.lineBytes
    SimConfig.compile(new ReadOnlyCache(p4, makeCpuConfig(), memDataWidth = 32)).doSim("icache_plru_4way") { dut =>
      dut.clockDomain.forkStimulus(10)
      initInputs(dut)
      val mem = mutable.Map[Int, Long]()
      val resp = new MemResponder(dut, mem)
      resp.start()
      dut.clockDomain.waitSampling(2)

      // Fill ways 0..3 in set 0 + 1 line in set 1
      for (k <- 0 until 4) {
        issueSingle(dut, k * s4 + 4 * k, k)._1 shouldBe readWordFromMem(mem, k * s4 + 4 * k)
      }
      issueSingle(dut, p4.lineBytes, 10)._1 shouldBe readWordFromMem(mem, p4.lineBytes)
      resp.memReqCount shouldBe 40

      // Touch way 0: root -> right subtree, right node still points to way 2 -> victim must be way 2
      issueSingle(dut, 0 * s4 + 0x10, 11)._1 shouldBe readWordFromMem(mem, 0 * s4 + 0x10)
      resp.memReqCount shouldBe 40

      // 5th tag evicts way 2
      issueSingle(dut, 4 * s4 + 4, 12)._1 shouldBe readWordFromMem(mem, 4 * s4 + 4)
      resp.memReqCount shouldBe 48

      // Ways 0, 1, 3 and set 1 still hit; evicted tag 2 misses
      issueSingle(dut, 0 * s4 + 0x18, 1)._1 shouldBe readWordFromMem(mem, 0 * s4 + 0x18)
      issueSingle(dut, 1 * s4 + 0x18, 2)._1 shouldBe readWordFromMem(mem, 1 * s4 + 0x18)
      issueSingle(dut, 3 * s4 + 0x18, 3)._1 shouldBe readWordFromMem(mem, 3 * s4 + 0x18)
      issueSingle(dut, p4.lineBytes + 4, 4)._1 shouldBe readWordFromMem(mem, p4.lineBytes + 4)
      resp.memReqCount shouldBe 48
      issueSingle(dut, 2 * s4 + 8, 5)._1 shouldBe readWordFromMem(mem, 2 * s4 + 8)
      resp.memReqCount shouldBe 56
    }
  }
}
