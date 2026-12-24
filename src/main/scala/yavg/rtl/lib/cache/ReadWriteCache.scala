package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbCmd, BmbParameter, BmbSourceParameter}
import spinal.lib.misc.pipeline.Payload

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{FlowSink, SlotPool, StreamSink}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

/** Write-through, write-no-allocate read/write cache with posted writes and blocking read refill.
  *
  * Internal SRAM and downstream BMB beat widths match `cpuParam.access.dataWidth` (`<= lineBits`).
  * Narrower/wider external memories are decoupled via downstream BMB interconnects.
  */
class ReadWriteCache(
    val param: CacheParam,
    val cpuParam: BmbParameter,
    val writeQueueDepth: Int = 8
) extends Component {
  private val cpuDataWidth = cpuParam.access.dataWidth
  private val cpuBeatBytes = cpuDataWidth / 8
  private val addrWidth = cpuParam.access.addressWidth

  require(!cpuParam.access.allowBurst, "ReadWriteCache requires a single-beat CPU BMB port")
  require(
    cpuDataWidth >= 8 && isPow2(cpuDataWidth) && param.lineBits % cpuDataWidth == 0,
    s"CPU dataWidth ($cpuDataWidth) must be a power of 2 dividing cache line width (${param.lineBits})"
  )
  require(
    writeQueueDepth >= 2 && isPow2(writeQueueDepth),
    s"writeQueueDepth ($writeQueueDepth) must be a power of 2 >= 2"
  )

  private val burstLen = param.lineBytes / cpuBeatBytes
  private val beatWidth = log2Up(burstLen)
  private val byteOffWidth = log2Up(cpuBeatBytes)
  private val writeSlotWidth = log2Up(writeQueueDepth)

  private case class MemContext() extends Bundle {
    val isWrite = Bool()
    val writeSlot = UInt(writeSlotWidth bits)
  }

  // Single BMB source guarantees strict response ordering and safe downstream BmbDownSizerBridge assembly.
  val memParam: BmbParameter = BmbAccessParameter(addrWidth, cpuDataWidth)
    .addSources(
      1,
      BmbSourceParameter(
        contextWidth = MemContext().getBitsWidth,
        lengthWidth = param.offsetWidth,
        alignment = BmbParameter.BurstAlignement.LENGTH,
        canRead = true,
        canWrite = true,
        canMask = true,
        maximumPendingTransaction = writeQueueDepth + 1
      )
    )
    .toBmbParameter()

  val io = new Bundle {
    val cpu = slave(Bmb(cpuParam))
    val mem = master(Bmb(memParam))
    val invalidate = in Bool ()
  }

  private val arrays = new Area {
    case class DataWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val set = UInt(param.setWidth bits)
      val beat = UInt(beatWidth bits)
      val data = Bits(cpuDataWidth bits)
      val mask = Bits(cpuBeatBytes bits)
    }
    val writeData = FlowSink(DataWrite())
    private val dataMems = Seq.fill(param.ways)(Mem(Bits(cpuDataWidth bits), param.sets * burstLen))

    writeData.onFire { w =>
      val writeAddr = w.set @@ w.beat
      for (way <- 0 until param.ways) {
        when(w.way === way) {
          dataMems(way).write(writeAddr, w.data, mask = w.mask)
        }
      }
    }

    case class TagWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val set = UInt(param.setWidth bits)
      val tag = UInt(param.tagWidth(addrWidth) bits)
    }
    val writeTag = FlowSink(TagWrite())
    private val validBits = Vec.fill(param.ways)(Reg(Bits(param.sets bits)) init 0)
    private val tagMems = Seq.fill(param.ways)(Mem(UInt(param.tagWidth(addrWidth) bits), param.sets))

    case class ReplHit() extends Bundle {
      val set = UInt(param.setWidth bits)
      val way = UInt(param.wayWidth bits)
    }
    val recordHit = FlowSink(ReplHit())
    private val repl = param.replacement.build(param.sets, param.ways)

    writeTag.onFire { w =>
      for (way <- 0 until param.ways) {
        when(w.way === way) {
          tagMems(way).write(w.set, w.tag)
          validBits(way)(w.set) := True
        }
      }
      repl.recordFill(w.set, w.way)
    }

    recordHit.onFire { h =>
      repl.recordHit(h.set, h.way)
    }

    def readValids(set: UInt): Bits =
      Vec.tabulate(param.ways)(w => validBits(w)(set)).asBits

    def readSync(set: UInt, beat: UInt, enable: Bool): (Vec[UInt], Vec[Bits]) = {
      val addr = set @@ beat
      val tags = Vec.tabulate(param.ways)(w => tagMems(w).readSync(set, enable = enable))
      val data = Vec.tabulate(param.ways)(w => dataMems(w).readSync(addr, enable = enable))
      (tags, data)
    }

    def selectVictim(set: UInt): UInt = repl.selectVictim(set)

    // Placed last in this Area so same-cycle invalidate overrides writeTag and recordHit.
    when(io.invalidate) {
      validBits.foreach(_ := 0)
      repl.clear()
    }
  }

  private def splitOffset(offset: UInt): (UInt, UInt) = {
    val beat = UInt(beatWidth bits)
    val byteOff = UInt(byteOffWidth bits)
    (beat, byteOff) := offset
    (beat, byteOff)
  }

  private val writeEngine = new Area {
    case class Req() extends Bundle {
      val address = UInt(addrWidth bits)
      val data = Bits(cpuDataWidth bits)
      val mask = Bits(cpuBeatBytes bits)
    }
    val push = StreamSink(Req())
    val mem = Bmb(memParam)

    private val slotPool = SlotPool(writeQueueDepth)
    private val inflightAddr = Vec.fill(writeQueueDepth)(Reg(UInt(param.lineAddrWidth(addrWidth) bits)))

    case class QueuedWrite() extends Bundle {
      val req = Req()
      val slotId = UInt(writeSlotWidth bits)
    }
    private val cmdFifo = StreamFifo(QueuedWrite(), writeQueueDepth)

    cmdFifo.io.push.translateFrom(StreamJoin(push.stream, slotPool.alloc)) { (q, in) =>
      q.assign(req = in._1, slotId = in._2)
    }

    push.onFire { req =>
      inflightAddr(slotPool.alloc.payload) := param.decodeAddr(req.address).lineAddr
    }

    mem.cmd.translateFrom(cmdFifo.io.pop) { (cmd, q) =>
      val addr = param.decodeAddr(q.req.address)
      val (beat, _) = splitOffset(addr.offset)
      val ctx = MemContext().assign(isWrite = True, writeSlot = q.slotId)

      cmd.setWrite()
      cmd.fragment.assignSome(
        address = addr.lineAddr @@ beat @@ U(0, byteOffWidth bits), length = U(cpuBeatBytes - 1),
        data = q.req.data, mask = q.req.mask, source = U(0), context = ctx.asBits
      )
      cmd.last := True
    }

    private val rsp = mem.rsp.freeRun()
    when(rsp.fire) {
      assert(rsp.isSuccess, "ReadWriteCache received BMB error response on write")
      assert(rsp.last, "ReadWriteCache expected single-beat write response")
      slotPool.free(rsp.context.as(MemContext()).writeSlot)
    }

    def hasInflight(lineAddr: UInt): Bool =
      Vec.tabulate(writeQueueDepth)(i => slotPool.used(i) && inflightAddr(i) === lineAddr).asBits.orR
  }

  private val refillEngine = new Area {
    case class Cmd() extends Bundle {
      val address = UInt(addrWidth bits)
      val victimWay = UInt(param.wayWidth bits)
    }
    val cmd = StreamSink(Cmd())
    val rsp = Stream(Bits(cpuDataWidth bits))
    val mem = Bmb(memParam)
    val arrayWriteFire = Bool()

    // 1-cycle halfPipe ensures mem requests start after any same-cycle invalidate on cmd.fire
    // and breaks the combinational ready path back into frontend.tagCheckCtrl.
    private val (reqCmd, rspCmd) = StreamFork2(cmd.stream.halfPipe(), synchronous = false)

    mem.cmd.translateFrom(reqCmd) { (cmd, req) =>
      val reqAddr = param.decodeAddr(req.address)
      val ctx = MemContext().assign(isWrite = False, writeSlot = U(0))

      cmd.setRead()
      cmd.fragment.assignSome(
        address = reqAddr.lineAddr @@ U(0, param.offsetWidth bits), length = U(param.lineBytes - 1),
        data = B(0), mask = B(0), source = U(0), context = ctx.asBits
      )
      cmd.last := True
    }

    private val rspCollector = new Area {
      private val beatCnt = Counter(burstLen)
      private val staleRefill = RegInit(False)
      private val refillBeat = Reg(Bits(cpuDataWidth bits))
      private val rspOut = Stream(Bits(cpuDataWidth bits))

      arrayWriteFire := False
      mem.rsp.setBlocked()
      rspCmd.setBlocked()
      rspOut.setIdle()

      when(rspCmd.valid) {
        when(io.invalidate) {
          staleRefill := True
        }

        val rspAddr = param.decodeAddr(rspCmd.address)
        val (targetBeat, _) = splitOffset(rspAddr.offset)
        val rspBeat = beatCnt.value
        val targetBeatHit = rspBeat === targetBeat
        val isLast = beatCnt.willOverflowIfInc

        mem.rsp.ready := !isLast || rspOut.ready
        rspCmd.ready := mem.rsp.fire && isLast

        when(mem.rsp.valid && isLast) {
          rspOut.valid := True
          rspOut.payload := Mux(targetBeatHit, mem.rsp.data, refillBeat)
        }

        when(mem.rsp.fire) {
          assert(mem.rsp.isSuccess, "ReadWriteCache received BMB error response on refill")
          assert(mem.rsp.last === isLast, "ReadWriteCache refill burst length mismatch")

          arrayWriteFire := arrays.writeData(
            way = rspCmd.victimWay, set = rspAddr.set, beat = rspBeat,
            data = mem.rsp.data, mask = B(cpuBeatBytes bits, default -> true)
          ).fire

          when(targetBeatHit) {
            refillBeat := mem.rsp.data
          }
          beatCnt.increment()

          when(isLast) {
            when(!staleRefill && !io.invalidate) {
              arrays.writeTag(way = rspCmd.victimWay, set = rspAddr.set, tag = rspAddr.tag)
            }
            staleRefill := False
          }
        }
      }

      // 1-cycle halfPipe isolates array writes from the next frontend lookup and cuts cpu.rsp.ready -> mem.rsp.ready.
      rsp << rspOut.halfPipe()
    }
  }

  private val frontend = new PipelineArea {
    private val reqCmd = Payload(BmbCmd(cpuParam))
    private val lookupValids = Payload(Bits(param.ways bits))

    val lookupCtrl = CtrlLink()
    val tagCheckCtrl = CtrlLink()
    lookupCtrl >-> tagCheckCtrl

    val lookupStage = new lookupCtrl.Area {
      up.driveFrom(io.cpu.cmd) { (node, cmd) =>
        node(reqCmd) := cmd.fragment
        // Snapshot validBits alongside readSync so tagCheckCtrl stays invariant while halted during refill.
        node(lookupValids) := arrays.readValids(param.decodeAddr(cmd.address).set).andMask(!io.invalidate)
      }

      val addr = param.decodeAddr(this(reqCmd).address)
      val (beat, byteOff) = splitOffset(addr.offset)
      // Stall 1 cycle on any same-set write in tagCheckCtrl (without waiting for tag compare)
      // to prevent FPGA BSRAM read-during-write hazards while keeping hit logic off cpu.cmd.ready.
      val tagCheckWriteConflict =
        tagCheckCtrl.isValid && tagCheckCtrl(reqCmd).isWrite &&
          param.decodeAddr(tagCheckCtrl(reqCmd).address).set === addr.set
      haltWhen(tagCheckWriteConflict)

      when(down.isFiring) {
        assert(byteOff === 0, "ReadWriteCache requires beat-aligned CPU addresses")
        if (cpuParam.access.lengthWidth > 0) {
          assert(this(reqCmd).length === cpuBeatBytes - 1, "ReadWriteCache requires full-beat CPU transfers")
        }
      }

      val (wayTags, wayData) = arrays.readSync(
        set = addr.set,
        beat = beat,
        enable = down.isFiring
      )
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val cmd = this(reqCmd)
      val addr = param.decodeAddr(cmd.address)
      val (beat, _) = splitOffset(addr.offset)
      val valids = this(lookupValids)
      val wayHits = Vec.tabulate(param.ways)(w => valids(w) && lookupStage.wayTags(w) === addr.tag).asBits
      val hit = wayHits.orR
      val hitWay = OHToUInt(wayHits)
      val rspData = Bits(cpuDataWidth bits).assignDontCare()

      when(cmd.isWrite) {
        val writeMask =
          if (cpuParam.access.canMask) cmd.mask else B(cpuBeatBytes bits, default -> true)

        call(writeEngine.push)(address = cmd.address, data = cmd.data, mask = writeMask)

        when(hit) {
          call(arrays.writeData)(way = hitWay, set = addr.set, beat = beat, data = cmd.data, mask = writeMask)
          call(arrays.recordHit)(set = addr.set, way = hitWay)
        }
      } otherwise {
        when(hit) {
          rspData := MuxOH(wayHits, lookupStage.wayData)
          call(arrays.recordHit)(set = addr.set, way = hitWay)
        } otherwise {
          val rawHazard = writeEngine.hasInflight(addr.lineAddr)
          // Wait for any inflight posted write to the same cache line before issuing a Read Miss refill.
          when(rawHazard) {
            haltIt()
          } otherwise {
            val invalidMask = ~valids
            val victimWay =
              Mux(invalidMask =/= 0, OHToUInt(OHMasking.first(invalidMask)), arrays.selectVictim(addr.set))

            call(refillEngine.cmd)(address = cmd.address, victimWay = victimWay)
            rspData := joinStream(refillEngine.rsp, synchronous = true)
          }
        }
      }

      down.driveTo(io.cpu.rsp) { (rsp, _) =>
        rsp.setSuccess()
        rsp.fragment.assignSome(data = rspData, source = cmd.source, context = cmd.context)
        rsp.last := True
      }
    }
  }

  private val rspCtx = io.mem.rsp.context.as(MemContext())
  private val memRspDemux = StreamDemux(io.mem.rsp, rspCtx.isWrite.asUInt, 2)

  io.mem.cmd << StreamArbiterFactory().lowerFirst.on(Seq(refillEngine.mem.cmd, writeEngine.mem.cmd))
  refillEngine.mem.rsp << memRspDemux(0)
  writeEngine.mem.rsp << memRspDemux(1)
  frontend.build()

  assert(
    !(frontend.lookupCtrl.down.isFiring && refillEngine.arrayWriteFire),
    "ReadWriteCache lookup readSync must not overlap refill array writes"
  )
}
