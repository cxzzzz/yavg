package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbCmd, BmbParameter, BmbRsp, BmbSourceParameter}
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{CtrlArea, SlotPool, StreamSink}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea, PipelineEndpoint}

/** Write-through, write-no-allocate non-blocking read/write cache with posted writes, MSHR refills,
  * wakeup replay, and drain-before-invalidate.
  *
  * Upstream CPU contract: at most 1 in-flight transaction per BMB `source` (standard BMB cross-source
  * OOO, enforced via hardware assertion). Internal SRAM and downstream BMB beat widths match
  * `cpuParam.access.dataWidth`.
  */
class ReadWriteCache(
    val param: CacheParam,
    val cpuParam: BmbParameter,
    val writeQueueDepth: Int = 8
) extends Component {
  require(!cpuParam.access.allowBurst, "ReadWriteCache requires a single-beat CPU BMB port")
  require(
    writeQueueDepth >= 2 && isPow2(writeQueueDepth),
    s"writeQueueDepth ($writeQueueDepth) must be a power of 2 >= 2"
  )

  private val layout = CacheLayout(
    param, cpuParam.access.addressWidth, beatBits = cpuParam.access.dataWidth, wordBits = cpuParam.access.dataWidth
  )
  private val mshrEngine =
    new MshrRefillEngine(layout, cpuParam, param.mshrCount, param.waitCount, withWriteMask = true)
  private val writeSlotWidth = log2Up(writeQueueDepth)
  private val memSlotWidth = writeSlotWidth max mshrEngine.mshrIdWidth

  private case class MemContext() extends Bundle {
    val isWrite = Bool()
    val slot = UInt(memSlotWidth bits)
  }

  // Single BMB source guarantees non-interleaved bursts and safe downstream BmbDownSizerBridge assembly.
  val memParam: BmbParameter = BmbAccessParameter(layout.addrWidth, layout.beatBits)
    .addSources(1, BmbSourceParameter(
      contextWidth = MemContext().getBitsWidth, lengthWidth = layout.offsetWidth,
      alignment = BmbParameter.BurstAlignement.LENGTH, canRead = true, canWrite = true,
      canMask = true, maximumPendingTransaction = writeQueueDepth + param.mshrCount
    ))
    .toBmbParameter()

  val io = new Bundle {
    val cpu = slave(Bmb(cpuParam))
    val mem = master(Bmb(memParam))
    val invalidate = slave(Event)
  }

  private val arrays = new CacheArrays(layout, withMask = true)

  private val writeEngine = new Area {
    case class Req() extends Bundle {
      val address = UInt(layout.addrWidth bits)
      val data = Bits(layout.beatBits bits)
      val mask = Bits(layout.beatBytes bits)
    }
    val push = StreamSink(Req())
    val mem = Bmb(memParam)

    private val slotPool = SlotPool(writeQueueDepth)
    private val inflightAddr = Vec.fill(writeQueueDepth)(Reg(UInt(layout.lineAddrWidth bits)))

    case class QueuedWrite() extends Bundle {
      val req = Req()
      val slotId = UInt(writeSlotWidth bits)
    }
    private val cmdFifo = new StreamFifo(
      QueuedWrite(),
      writeQueueDepth,
      withAsyncRead = true,
      forFMax = true,
      useVec = true
    )

    private val enqueue = new CtrlArea {
      val req = get(push)
      val slotId = get(slotPool.alloc)
      put(cmdFifo.io.push, synchronous = true)(req = req, slotId = slotId)
      when(isFiring) {
        inflightAddr(slotId) := layout.decodeAddr(req.address).lineAddr
      }
    }

    mem.cmd.translateFrom(cmdFifo.io.pop) { (cmd, q) =>
      val addr = layout.decodeAddr(q.req.address)
      val ctx = MemContext().assign(isWrite = True, slot = q.slotId.resized)

      cmd.setWrite()
      cmd.fragment.assignSome(
        address = addr.lineAddr @@ addr.beat @@ U(0, layout.byteWidth bits), length = U(layout.beatBytes - 1),
        data = q.req.data, mask = q.req.mask, source = U(0), context = ctx.asBits
      )
      cmd.last := True
    }

    private val rsp = mem.rsp.freeRun()
    when(rsp.fire) {
      assert(rsp.isSuccess, "ReadWriteCache received BMB error response on write")
      assert(rsp.last, "ReadWriteCache expected single-beat write response")
      slotPool.free(rsp.context.as(MemContext()).slot.resize(writeSlotWidth))
    }

    def hasInflight(lineAddr: UInt): Bool =
      Vec.tabulate(writeQueueDepth)(i => slotPool.used(i) && inflightAddr(i) === lineAddr).asBits.orR

    def busy: Bool = !slotPool.isEmpty
  }

  val rspPipe = Stream(Fragment(BmbRsp(cpuParam)))

  arrays.writeTag << mshrEngine.writeTag
  arrays.invalidateWay << mshrEngine.invalidateWay

  private val frontend = new PipelineArea {
    private val reqCmd = Payload(BmbCmd(cpuParam))
    private val lookupValids = Payload(Bits(layout.ways bits))

    val replayNode = Node()
    val cpuCtrl, lookupCtrl, tagCheckCtrl = CtrlLink()
    Seq[PipelineEndpoint](replayNode, cpuCtrl) >>
      ArbiterL(Some(StreamArbiterFactory().lowerFirst.noLock)) >>
      lookupCtrl >-> tagCheckCtrl
    tagCheckCtrl.down.ready := True

    replayNode.driveFrom(mshrEngine.replay) { (n, r) =>
      val cmd = n(reqCmd)
      cmd.assignDontCare()
      cmd.setRead()
      cmd.assignSome(address = r.address, source = r.source, context = r.context)
    }

    cpuCtrl.up.driveFrom(io.cpu.cmd) { (n, c) =>
      n(reqCmd) := c.fragment
    }

    val cpuStage = new cpuCtrl.Area {
      val cmd = this(reqCmd)
      val addr = layout.decodeAddr(cmd.address)
      val tagCheckCmd = tagCheckCtrl(reqCmd)
      val tagCheckAddr = layout.decodeAddr(tagCheckCmd.address)

      val tagCheckRead = tagCheckCtrl.isValid && !tagCheckCmd.isWrite
      // Conservative WAR guard: exact on active refills, stalls writes during replay drain to avoid a wait-table CAM.
      val warStall = cmd.isWrite && (
        mshrEngine.hasRefill(addr.lineAddr) ||
          mshrEngine.hasPendingReplay ||
          (tagCheckRead && tagCheckAddr.lineAddr === addr.lineAddr)
      )

      // Conservative local admission guarantees tagCheckStage never stalls on mshrEngine.push.
      val need = Mux(tagCheckRead, U(2), U(1))
      val needWays = Mux(tagCheckRead && tagCheckAddr.set === addr.set, U(2), U(1))
      val knownSecondary = mshrEngine.hasRefill(addr.lineAddr)
      val canAdmit = mshrEngine.freeWaitCount >= need && (knownSecondary || (
        mshrEngine.freeMshrCount >= need &&
          mshrEngine.freeCmdCount >= need &&
          CountOne(~mshrEngine.reservedWays(addr.set)) >= needWays
      ))
      val readGuard = !cmd.isWrite && (!canAdmit || writeEngine.hasInflight(addr.lineAddr))

      haltWhen(io.invalidate.valid || warStall || readGuard)

      when(io.cpu.cmd.fire) {
        assert(addr.byte === 0, "ReadWriteCache requires beat-aligned CPU addresses")
        if (cpuParam.access.lengthWidth > 0) {
          assert(io.cpu.cmd.length === layout.beatBytes - 1, "ReadWriteCache requires full-beat CPU transfers")
        }
      }
    }

    val lookupStage = new lookupCtrl.Area {
      val cmd = this(reqCmd)
      val addr = layout.decodeAddr(cmd.address)
      val tagCheckCmd = tagCheckCtrl(reqCmd)
      val tagCheckAddr = layout.decodeAddr(tagCheckCmd.address)

      val rawStall =
        !cmd.isWrite && tagCheckCtrl.isValid && tagCheckCmd.isWrite && tagCheckAddr.set === addr.set

      haltWhen(mshrEngine.isWritingSet(addr.set) || rawStall)

      this(lookupValids) := arrays.lookupValids(addr.set)

      val (wayTags, wayData) =
        arrays.readSync(set = addr.set, beat = addr.beat, enable = down.isFiring, readData = !cmd.isWrite)
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val cmd = this(reqCmd)
      val addr = layout.decodeAddr(cmd.address)
      val valids = this(lookupValids)
      val wayHits =
        Vec.tabulate(layout.ways)(w => valids(w) && lookupStage.wayTags(w) === addr.tag).asBits
      val hit = wayHits.orR
      val hitWay = OHToUInt(wayHits)

      when(isValid) {
        assert(
          !mshrEngine.hasInflightSource(cmd.source),
          "ReadWriteCache requires at most 1 in-flight transaction per BMB source"
        )
      }

      // Single atomic rspPipe put keeps write responses ordered after writeEngine/SRAM commit.
      put(rspPipe, cmd.isWrite || hit, synchronous = true) { dst =>
        dst.setSuccess()
        dst.fragment.assignSome(
          data = Mux(cmd.isWrite, B(0), MuxOH(wayHits, lookupStage.wayData)),
          source = cmd.source,
          context = cmd.context
        )
        dst.last := True
      }
      when(hit) {
        put(arrays.recordHit)(set = addr.set, way = hitWay)
      }

      // Track first cycle of a store in tagCheckStage so mshrEngine conservatively yields dataMems write port
      // using pure FFs (disconnecting tagMems -> hit from mshrEngine.writeData.ready -> writeTag -> validBits).
      val storeDone = RegInit(False)
      val storeFirstCycle = !storeDone
      storeDone
        .setWhen(isValid && cmd.isWrite)
        .clearWhen(up.isMoving || down.isMoving || up.isCancel)

      when(cmd.isWrite) {
        val writeMask =
          if (cpuParam.access.canMask) cmd.mask else B(layout.beatBytes bits, default -> true)

        // Default synchronous=false decouples writeEngine.push (318-bit CE) from tagMems/hit while
        // synchronous rspPipe still guarantees write responses never precede commit.
        put(writeEngine.push)(address = cmd.address, data = cmd.data, mask = writeMask)
        // Store hit writes on storeFirstCycle while mshrEngine.writeData is halted (mutually exclusive via FlowSink).
        arrays.writeData.put(isValid && hit && storeFirstCycle)(
          way = hitWay, set = addr.set, beat = addr.beat, data = cmd.data, mask = writeMask
        )
      } elsewhen (!hit) {
        val victimWay = arrays.selectVictim(addr.set, mshrEngine.reservedWays(addr.set))
        put(mshrEngine.push)(address = cmd.address, victimWay = victimWay, source = cmd.source, context = cmd.context)
      }
    }
  }

  // Bottom bus wiring: drain-before-invalidate + adapt mshrEngine.mem and arbitrate with writeEngine.
  val storeReserveWrite =
    frontend.tagCheckCtrl.isValid && frontend.tagCheckStage.cmd.isWrite && frontend.tagCheckStage.storeFirstCycle
  arrays.writeData << mshrEngine.writeData.haltWhen(storeReserveWrite).toFlow

  val cacheIdle = !frontend.tagCheckCtrl.isValid && !mshrEngine.busy && !writeEngine.busy
  // Register invalidate.ready (gated by valid && !ready) to keep mshrEngine.busy off 1024-bit validBits reset fanout.
  io.invalidate.ready.setAsReg() init False
  io.invalidate.ready := io.invalidate.valid && cacheIdle && !io.invalidate.ready
  arrays.invalidate := io.invalidate.fire

  private val refillMemCmd = Stream(Fragment(BmbCmd(memParam)))
  refillMemCmd.translateFrom(mshrEngine.mem.cmd) { (dst, src) =>
    val ctx = MemContext().assign(isWrite = False, slot = src.context.asUInt.resized)
    dst.setRead()
    dst.fragment.assignSome(
      address = src.address, length = src.length, data = B(0), mask = B(0), source = U(0), context = ctx.asBits
    )
    dst.last := src.last
  }

  private val rspCtx = io.mem.rsp.context.as(MemContext())
  private val memRspDemux = StreamDemux(io.mem.rsp, rspCtx.isWrite.asUInt, 2)

  io.mem.cmd << StreamArbiterFactory().lowerFirst.on(Seq(refillMemCmd, writeEngine.mem.cmd))
  mshrEngine.mem.rsp.translateFrom(memRspDemux(0)) { (dst, src) =>
    dst.fragment.assignSome(
      opcode = src.opcode, data = src.data, source = U(0),
      context = src.context.as(MemContext()).slot.resize(mshrEngine.mshrIdWidth).asBits
    )
    dst.last := src.last
  }
  writeEngine.mem.rsp << memRspDemux(1)

  io.cpu.rsp << rspPipe.m2sPipe()

  frontend.build()

  assert(
    !(frontend.lookupCtrl.down.isFiring && mshrEngine.writeData.fire &&
      frontend.lookupStage.addr.set === mshrEngine.writeData.payload.set),
    "ReadWriteCache lookup readSync must not overlap same-set refill array writes"
  )
  assert(
    !(frontend.lookupCtrl.down.isFiring && !frontend.lookupStage.cmd.isWrite &&
      arrays.writeData.flow.fire && frontend.lookupStage.addr.set === arrays.writeData.flow.payload.set),
    "ReadWriteCache read lookup must not overlap same-set dataMems writes"
  )
}
