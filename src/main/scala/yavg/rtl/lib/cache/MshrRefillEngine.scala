package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{CtrlArea, FlowSink, UpDownCounter}

/** Non-blocking read refill & replay engine with primary MSHR table and shared wait table.
  *
  * Refills cache arrays from `mem` and wakes completed waiters back to the cache frontend via
  * `replay` so all CPU responses share the frontend hit path. Admission control is owned by the
  * frontend using the exposed free-slot queries so `push` never backpressures.
  */
private[cache] class MshrRefillEngine(
    layout: CacheLayout,
    cpuParam: BmbParameter,
    mshrCount: Int,
    waitCount: Int,
    withWriteMask: Boolean = false
) extends Area {
  require(mshrCount >= 1, s"mshrCount ($mshrCount) must be >= 1")
  require(
    waitCount >= (mshrCount max 2),
    s"waitCount ($waitCount) must be >= max(mshrCount=$mshrCount, 2)"
  )

  private val sourceWidth = cpuParam.access.sourceWidth
  private val contextWidth = cpuParam.access.contextWidth
  val mshrIdWidth: Int = log2Up(mshrCount)

  case class MissReq() extends Bundle {
    val address = UInt(layout.addrWidth bits)
    val victimWay = UInt(layout.wayWidth bits)
    val source = UInt(sourceWidth bits)
    val context = Bits(contextWidth bits)
  }
  val push = FlowSink(MissReq())

  case class ReplayReq() extends Bundle {
    val address = UInt(layout.addrWidth bits)
    val source = UInt(sourceWidth bits)
    val context = Bits(contextWidth bits)
  }
  val replay = Stream(ReplayReq())

  val writeData = Stream(CacheDataWrite(layout, withWriteMask))
  val writeTag = Flow(CacheTagWrite(layout))
  val invalidateWay = Flow(CacheWaySet(layout))

  // Single BMB source guarantees non-interleaved bursts (required by SpinalHDL BmbDownSizerBridge);
  // internal tables index by mshrId with per-MSHR beat counters so multi-source OOO mem is trivial later.
  val memParam: BmbParameter = BmbAccessParameter(layout.addrWidth, layout.beatBits)
    .addSources(1, BmbSourceParameter(
      contextWidth = mshrIdWidth, lengthWidth = layout.offsetWidth,
      alignment = BmbParameter.BurstAlignement.LENGTH, canRead = true, canWrite = false,
      canMask = false, maximumPendingTransaction = mshrCount
    ))
    .toBmbParameter()
  val mem = Bmb(memParam)

  private case class MshrEntry() extends Bundle {
    val tag = UInt(layout.tagWidth bits)
    val set = UInt(layout.setWidth bits)
    val victimWay = UInt(layout.wayWidth bits)
    val beatCnt = UInt(layout.beatWidth bits)

    def lineAddr: UInt = tag @@ set
  }

  private case class WaitEntry() extends Bundle {
    val mshrId = UInt(mshrIdWidth bits)
    val address = UInt(layout.addrWidth bits)
    val source = UInt(sourceWidth bits)
    val context = Bits(contextWidth bits)
  }

  private val mshrValid = Reg(Bits(mshrCount bits)) init 0
  private val mshrEntries = Vec.fill(mshrCount)(Reg(MshrEntry()))
  private val waitValid = Reg(Bits(waitCount bits)) init 0
  private val waitReady = Reg(Bits(waitCount bits)) init 0
  private val waitEntries = Vec.fill(waitCount)(Reg(WaitEntry()))

  // Shallow register FIFO decouples mem.cmd.ready from intake, keeps 1-cycle post-alloc latency,
  // and guarantees valid&&!ready payload stability without scaling with mshrCount.
  private val cmdFifo =
    new StreamFifo(UInt(mshrIdWidth bits), depth = 2, withAsyncRead = true, forFMax = true, useVec = true)

  // Register mem.rsp so writeData.valid is a pure register (zero comb path into frontend lookup).
  private val rspBuf = mem.rsp.m2sPipe()

  private def lineMatchOh(lineAddr: UInt): Bits =
    Vec.tabulate(mshrCount)(i => mshrValid(i) && mshrEntries(i).lineAddr === lineAddr).asBits

  def hasRefill(lineAddr: UInt): Bool = lineMatchOh(lineAddr).orR

  def isWritingSet(set: UInt): Bool = writeData.valid && writeData.payload.set === set

  def reservedWays(set: UInt): Bits =
    Seq
      .tabulate(mshrCount) { i =>
        UIntToOh(mshrEntries(i).victimWay, layout.ways).andMask(mshrValid(i) && mshrEntries(i).set === set)
      }
      .reduce(_ | _)

  def hasInflightSource(source: UInt): Bool =
    Vec.tabulate(waitCount)(i => waitValid(i) && waitEntries(i).source === source).asBits.orR

  val freeCmdCount: UInt = cmdFifo.io.availability
  val hasPendingReplay: Bool = (waitValid & waitReady).orR
  val busy: Bool = mshrValid.orR || waitValid.orR

  mem.cmd.translateFrom(cmdFifo.io.pop) { (cmd, mshrId) =>
    cmd.setRead()
    cmd.fragment.assignSome(
      address = mshrEntries(mshrId).lineAddr @@ U(0, layout.offsetWidth bits),
      length = U(layout.lineBytes - 1), source = U(0), context = mshrId.asBits
    )
    cmd.last := True
  }

  // Streams refill beats directly into CacheArrays; invalidates multi-beat victims on beat 0
  // and installs tag / wakes waiters on the last beat.
  private val refill = new CtrlArea {
    val rsp = get(rspBuf)
    val mshrId = rsp.context.asUInt
    val mshr = mshrEntries(mshrId)
    val beat = mshr.beatCnt
    val isLastBeat = beat === (layout.burstLen - 1)

    writeTag.setIdle()
    invalidateWay.setIdle()

    put(writeData, synchronous = true) { w =>
      w.assignSome(way = mshr.victimWay, set = mshr.set, beat = beat, data = rsp.data)
      if (withWriteMask) w.mask.setAll()
    }
    if (layout.burstLen > 1) {
      when(beat === 0) {
        put(invalidateWay)(way = mshr.victimWay, set = mshr.set)
      }
    }
    when(isLastBeat) {
      put(writeTag)(way = mshr.victimWay, set = mshr.set, tag = mshr.tag)
    }

    when(isFiring) {
      assert(mshrValid(mshrId), "MshrRefillEngine received response for inactive MSHR")
      assert(rsp.isSuccess, "MshrRefillEngine received BMB error response")
      assert(rsp.last === isLastBeat, "MshrRefillEngine refill burst length mismatch")
      when(isLastBeat) {
        mshrValid(mshrId) := False
        for (i <- 0 until waitCount) {
          when(waitValid(i) && !waitReady(i) && waitEntries(i).mshrId === mshrId) {
            waitReady(i) := True
          }
        }
      } otherwise {
        if (layout.burstLen > 1) {
          mshrEntries(mshrId).beatCnt := beat + 1
        }
      }
    }
  }

  // Frontend admission guarantees cmdFifo has space whenever push fires; wrap as Flow + overflow assert
  // so CtrlArea.isFiring does not gate waitEntries/mshrEntries CEs on lineMatchOh -> cmdFifo.ready.
  val cmdPush = Flow(UInt(mshrIdWidth bits))
  val cmdOverflow = Bool()
  cmdFifo.io.push << cmdPush.toStream(cmdOverflow)
  assert(!cmdOverflow, "MshrRefillEngine cmdFifo overflow")

  // Miss intake: merges secondary misses into active MSHR (even mid-refill) or allocates a new MSHR.
  private val intake = new CtrlArea {
    val miss = get(push)
    val addr = layout.decodeAddr(miss.address)

    val matchOh = lineMatchOh(addr.lineAddr)
    val isSecondary = matchOh.orR
    val matchId = OHToUInt(matchOh)

    val freeMshrId = OHToUInt(OHMasking.first(~mshrValid))
    val freeWaitId = OHToUInt(OHMasking.first(~waitValid))

    cmdPush.setIdle()
    when(!isSecondary) {
      put(cmdPush)(_ := freeMshrId)
    }

    when(isFiring) {
      assert(!waitValid.andR, "MshrRefillEngine wait table overflow")
      val mshrFinishing = refill.isFiring && refill.isLastBeat && (refill.mshrId === matchId)

      waitValid(freeWaitId) := True
      waitReady(freeWaitId) := isSecondary && mshrFinishing
      waitEntries(freeWaitId).assign(
        mshrId = Mux(isSecondary, matchId, freeMshrId),
        address = miss.address, source = miss.source, context = miss.context
      )

      when(!isSecondary) {
        assert(!mshrValid.andR, "MshrRefillEngine MSHR table overflow")
        assert(!reservedWays(addr.set)(miss.victimWay), "MshrRefillEngine selected reserved victimWay")
        mshrValid(freeMshrId) := True
        mshrEntries(freeMshrId).assign(
          tag = addr.tag, set = addr.set, victimWay = miss.victimWay,
          beatCnt = U(0, layout.beatWidth bits)
        )
      }
    }
  }

  // Pipelines waiter selection via m2sPipe while keeping waitValid set until replay.fire
  // so waitValid remains the single source of truth for in-flight waiter membership.
  private val replayOut = new Area {
    case class Selected() extends Bundle {
      val id = UInt(log2Up(waitCount) bits)
      val req = ReplayReq()
    }
    val raw = Stream(Selected())
    val piped = raw.m2sPipe()

    val readyMask = waitValid & waitReady & ~UIntToOh(piped.id, waitCount).andMask(piped.valid)
    val nextId = OHToUInt(OHMasking.first(readyMask))
    val nextEntry = waitEntries(nextId)

    raw.valid := readyMask.orR
    raw.id := nextId
    raw.req.assign(address = nextEntry.address, source = nextEntry.source, context = nextEntry.context)

    replay.translateFrom(piped)((dst, src) => dst := src.req)
    when(replay.fire) {
      waitValid(piped.id) := False
    }
  }

  val freeMshrCount: UpDownCounter = UpDownCounter(
    maxValue = mshrCount,
    initValue = mshrCount,
    inc = refill.isFiring && refill.isLastBeat,
    dec = intake.isFiring && !intake.isSecondary
  )
  val freeWaitCount: UpDownCounter = UpDownCounter(
    maxValue = waitCount,
    initValue = waitCount,
    inc = replay.fire,
    dec = intake.isFiring
  )
}
