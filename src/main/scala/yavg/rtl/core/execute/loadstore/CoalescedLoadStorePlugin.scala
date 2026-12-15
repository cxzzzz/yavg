package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.{Flow, OHMasking, OHToUInt, Stream, boolPimped, master}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusConfig}

case class CoalescedLoadStoreMemTag(
    bufDepth: Int,
    threadNumPerWarp: Int,
    dCacheDataWidth: Int
) extends Bundle {
  val fence = Bool()
  val bufIdx = UInt(log2Up(bufDepth) bits)
  val threadMap = Vec.fill(threadNumPerWarp) {
    Flow(UInt(log2Up(dCacheDataWidth / 8) bits))
  }
}

class CoalescedLoadStorePlugin(cp: YavgCoreParam, rspBufSize: Int)
    extends ExecutePlugin
    with LoadStoreService {
  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum {
    val LD, ST, FENCE = newElement()
  }

  val pre = during setup new Area {
    assert(
      ((cp.dCacheDataWidth % cp.xlen) == 0) && isPow2(
        cp.dCacheDataWidth / cp.xlen
      )
    )

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()

    val op = Payload(OPType())
    val dataSize = Payload(UInt(log2Up((cp.xlen / 8) + 1) bits))
    val signed = Payload(Bool())

    decodeDefault(ScheduleService.earlyResume -> True)

    add(Yavg.LW()).decode(op -> OPType.LD, dataSize -> U(4), signed -> True)
    add(Yavg.LH()).decode(op -> OPType.LD, dataSize -> U(2), signed -> True)
    add(Yavg.LB()).decode(op -> OPType.LD, dataSize -> U(1), signed -> True)
    add(Yavg.LHU()).decode(op -> OPType.LD, dataSize -> U(2), signed -> False)
    add(Yavg.LBU()).decode(op -> OPType.LD, dataSize -> U(1), signed -> False)
    add(Yavg.SW()).decode(op -> OPType.ST, dataSize -> U(4))
    add(Yavg.SH()).decode(op -> OPType.ST, dataSize -> U(2))
    add(Yavg.SB()).decode(op -> OPType.ST, dataSize -> U(1))

    // add(Yavg.FENCE()).decode(op -> OPType.FENCE, dataSize -> U(0), ScheduleService.earlyResume -> False)

    setup()
  }

  def memTagGen = new CoalescedLoadStoreMemTag(
    rspBufSize,
    cp.threadNumPerWarp,
    cp.dCacheDataWidth
  )
  lazy val memIf = host.rework {
    Vec.fill(1) {
      master(
        CoreMemBus(
          CoreMemBusConfig(
            dataWidth = cp.dCacheDataWidth,
            addrWidth = cp.addrWidth,
            flagsGen = new DataMemFlags(),
            tagGen = Bits(memTagGen.getBitsWidth bit)
          )
        )
      )
    }
  }

  val logic = during build new Area {

    val inNode, reqNode, outNode = Node()
    val coalesceCtrl, reorderInCtrl, reorderOutCtrl, preRwCtrl = CtrlLink()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(rspBufSize) bits)

    inNode >> ForkL(false) >> Seq(coalesceCtrl, preRwCtrl)
    preRwCtrl >> pre.rwNode

    coalesceCtrl >> ForkL(true) >> Seq(reqNode, reorderInCtrl)
    reorderInCtrl >> ReorderL(rspBufSize)(
      reorderInAddr,
      reorderOutAddr
    ) >> reorderOutCtrl >> outNode >-> pre.wbNode

    val immExt = Payload(SInt(cp.xlen bits))
    val addrOffsetInCache = Payload(UInt(log2Up(cp.dCacheDataWidth / 8) bits))
    // val addrInCache = Payload(UInt(log2Up(cp.dCacheAddrWidth) bits))
    val addr = Payload(UInt(cp.xlen bits))
    val reqAddr = Payload(UInt(cp.addrWidth bits))
    val reqStrb = Payload(Bits(cp.dCacheDataWidth / 8 bits))
    val reqData = Payload(Bits(cp.dCacheDataWidth bits))
    val reqThreadMap = Payload(Vec.fill(cp.threadNumPerWarp) {
      Flow(UInt(log2Up(cp.dCacheDataWidth / 8) bits))
    })

    val isFirstReq, isLastReq = Payload(Bool())

    val in_ = new inNode.Area {
      immExt := this(IMM_I.value).asSInt.resize(cp.xlen)

      val strbPre =
        ((U(1) << pre.dataSize) - 1).asBits.resize(cp.dCacheDataWidth / 8)
      for (i <- 0 until cp.threadNumPerWarp) {
        this(addr, i) := (this(
          RS1.value,
          i
        ).asUInt.intoSInt + immExt).asUInt.resized
        this(addrOffsetInCache, i) := this(addr, i)(
          0 until log2Up(cp.dCacheDataWidth / 8)
        )
        this(reqAddr, i) := this(addr, i)(
          log2Up(cp.dCacheDataWidth / 8) until cp.addrWidth
        ) << log2Up(cp.dCacheDataWidth / 8)
        this(reqStrb, i) := (strbPre |<< this(addrOffsetInCache, i))
        this(reqData, i) := (this(RS2.value, i) << (8 * this(
          addrOffsetInCache,
          i
        ))).resized
        when(this.isFiring && cp.threadMask(i)) {
          assert(this(addrOffsetInCache, i) % pre.dataSize === 0)
        }
      }
    }

    val preRw = new preRwCtrl.Area {
      pre.rwNode.updatePC.setIdle()
      terminateWhen(pre.op === OPType.FENCE)
    }

    val coalesce = new coalesceCtrl.Area {
      val coalescedMask = Reg(Bits(cp.threadNumPerWarp bits)) init 0
      val firstReqIndex =
        OHToUInt(OHMasking.first(cp.threadMask & (~coalescedMask)))

      reqAddr := Vec((0 until cp.threadNumPerWarp).map(this(reqAddr, _)))(
        firstReqIndex
      )
      val hitMask = Vec(
        (0 until cp.threadNumPerWarp).map(this(reqAddr, _) === reqAddr)
      ).asBits & cp.threadMask

      reqStrb := (0 until cp.threadNumPerWarp)
        .map(i => Mux[Bits](hitMask(i), this(reqStrb, i), 0))
        .reduce(_ | _)
      reqData := (0 until cp.threadNumPerWarp)
        .map(i => Mux[Bits](hitMask(i), this(reqData, i), 0))
        .reduce(_ | _)
      for (i <- 0 until cp.threadNumPerWarp) {
        reqThreadMap(i).valid := hitMask(i)
        reqThreadMap(i).payload := this(addrOffsetInCache, i)
      }

      when(down.isFiring) {
        assert(pre.op =/= OPType.FENCE, "fence is not supported")
      }

      isFirstReq := coalescedMask === 0
      isLastReq := (hitMask | coalescedMask) === cp.threadMask
      when(this.down.isFiring) {
        when(isLastReq) {
          coalescedMask := 0
        } otherwise {
          coalescedMask := coalescedMask | hitMask
        }
      }
      this.duplicateWhen(!isLastReq)
    }

    val rspDataBuf = new Area {
      object State extends SpinalEnum {
        val IDLE, WAIT_DATA, VALID = newElement()
      }
      val state = Vec.fill(rspBufSize) { Reg(State()) init State.IDLE }
      val data = new Mem(
        Vec.fill(cp.threadNumPerWarp) { Bits(cp.xlen bits) },
        rspBufSize
      )
      val threadMask = Vec.fill(rspBufSize) {
        Reg(Bits(cp.threadNumPerWarp bits)) init 0
      }

      class PushPayload extends Bundle {
        val threadMask = Bits(cp.threadNumPerWarp bits)
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val push = new Stream(new PushPayload)
      push.payload.bufIdx := OHToUInt(
        OHMasking.first(Vec(state.map(_ === State.IDLE)).asBits)
      )
      push.ready := state.map(_ === State.IDLE).reduce(_ | _)
      when(push.fire) {
        state(push.payload.bufIdx) := State.WAIT_DATA
        threadMask(push.payload.bufIdx) := push.payload.threadMask
      }

      class PopPayload extends Bundle {
        val data = Vec.fill(cp.threadNumPerWarp) { Bits(cp.xlen bits) }
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val pop = new Stream(new PopPayload)
      pop.valid := state.map(_ === State.VALID).reduce(_ | _)
      pop.payload.bufIdx := OHToUInt(
        OHMasking.first(Vec(state.map(_ === State.VALID)).asBits)
      )
      pop.payload.data := data.readAsync(pop.payload.bufIdx)
      when(pop.fire) {
        assert(state(pop.payload.bufIdx) === State.VALID)
        state(pop.payload.bufIdx) := State.IDLE
      }

      class UpdatePayload extends Bundle {
        val threadMask = Bits(cp.threadNumPerWarp bits)
        val data = Vec.fill(cp.threadNumPerWarp) { Bits(cp.xlen bits) }
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val update = new Flow(new UpdatePayload)
      when(update.fire) {
        assert(state(update.payload.bufIdx) === State.WAIT_DATA)
        val nextThreadMask =
          threadMask(update.payload.bufIdx) & (~update.payload.threadMask)
        threadMask(update.payload.bufIdx) := nextThreadMask
        when(nextThreadMask === 0) {
          state(update.payload.bufIdx) := State.VALID
          data.write(
            update.payload.bufIdx,
            update.payload.data,
            mask = update.payload.threadMask
          )
        }
      }
    }

    reorderInAddr := rspDataBuf.push.payload.bufIdx
    val req = new reqNode.Area {
      val reqTag = memTagGen
      reqTag.fence := pre.op === OPType.FENCE
      reqTag.bufIdx := Mux(
        isFirstReq,
        reorderInAddr,
        RegNextWhen(reorderInAddr, cond = this.isFiring && isFirstReq)
      )
      reqTag.threadMap := reqThreadMap

      this.driveTo(memIf(0).req) { (dst, _) =>
        dst.mask := reqStrb
        dst.data := reqData
        dst.write := pre.op === OPType.ST
        dst.address := reqAddr
        dst.tag := reqTag.asBits
        dst.flags.fence := pre.op === OPType.FENCE
      }
    }

    val reorderIn = new reorderInCtrl.Area {
      haltWhen(isFirstReq && pre.op === OPType.LD && !rspDataBuf.push.ready)
      terminateWhen(!isFirstReq)
      rspDataBuf.push.valid := isFirstReq && down.isFiring && pre.op === OPType.LD
      rspDataBuf.push.payload.threadMask := cp.threadMask
      when(rspDataBuf.push.valid) {
        assert(rspDataBuf.push.fire)
      }
    }

    rspDataBuf.update.translateFrom(memIf(0).rsp.toFlow) { (dst, src) =>
      {
        val rspTag = src.tag.as(memTagGen)
        dst.bufIdx := rspTag.bufIdx
        for (i <- 0 until cp.threadNumPerWarp) {
          dst.threadMask(i) := rspTag.threadMap(i).valid
          dst.data(i) := src.data(rspTag.threadMap(i).payload * 8, cp.xlen bits)
        }
      }
    }

    reorderOutAddr := rspDataBuf.pop.payload.bufIdx
    val reorderOut = new reorderOutCtrl.Area {
      haltWhen(pre.op === OPType.LD && !rspDataBuf.pop.valid)
      rspDataBuf.pop.ready := pre.op === OPType.LD && up.isValid && down.isReady
      when(down.isFiring && pre.op === OPType.LD) {
        assert(rspDataBuf.pop.fire)
      }
      RD.strb.setAll()
      for (i <- 0 until cp.threadNumPerWarp) {
        switch[UInt](pre.dataSize) {
          for (size <- Seq(1, 2, 4)) {
            is(size) {
              val value = rspDataBuf.pop.payload.data(i)(0, size * 8 bits)
              val extValue = Mux[Bits](
                pre.signed,
                value.asSInt.resize(cp.xlen).asBits,
                value.resize(cp.xlen).asBits
              )
              this(RD.value, i) := extValue
            }
            default {
              this(RD.value, i).assignDontCare()
            }
          }
        }

      }
    }
  }
}
