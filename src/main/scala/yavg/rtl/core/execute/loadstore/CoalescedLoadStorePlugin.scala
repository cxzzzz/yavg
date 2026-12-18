package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbSourceParameter}
import spinal.lib.{Flow, OHMasking, OHToUInt, Stream, master}
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.pipeline.CtrlLink

case class CoalescedLoadStoreMemTag(
    bufDepth: Int,
    threadNumPerWarp: Int,
    dCacheDataWidth: Int
) extends Bundle {
  val isStore = Bool()
  val bufIdx = UInt(log2Up(bufDepth) bits)
  val threadMap = Vec.fill(threadNumPerWarp) {
    Flow(UInt(log2Up(dCacheDataWidth / 8) bits))
  }
}

class CoalescedLoadStorePlugin(cp: YavgCoreParam, rspBufSize: Int)
    extends ExecutePlugin
    with LoadStoreService {
  require(
    rspBufSize >= 2,
    s"CoalescedLoadStorePlugin rspBufSize must be at least 2, got $rspBufSize"
  )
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
  private val cacheBytes = cp.dCacheDataWidth / 8
  private val cacheAlignShift = log2Up(cacheBytes)
  private val lsuBmbParam = BmbAccessParameter(cp.addrWidth, cp.dCacheDataWidth)
    .addSources(1, BmbSourceParameter(contextWidth = memTagGen.getBitsWidth, lengthWidth = cacheAlignShift))
    .toBmbParameter()

  lazy val memIf = host.rework {
    Vec.fill(1) {
      master(Bmb(lsuBmbParam))
    }
  }

  val logic = during build new Area {

    val inNode, reqNode = Node()
    val coalesceCtrl, reorderInCtrl, reorderOutCtrl = CtrlLink()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(rspBufSize) bits)

    inNode >> coalesceCtrl >> ForkL(true) >> Seq(reqNode, reorderInCtrl)
    reorderInCtrl >> ReorderL(rspBufSize)(
      reorderInAddr,
      reorderOutAddr
    ) >> reorderOutCtrl >-> pre.wbNode

    val immExt = Payload(SInt(cp.xlen bits))
    val lineIdx = Payload(UInt(cp.addrWidth - cacheAlignShift bits))
    val addrOffsetInCache = Payload(UInt(cacheAlignShift bits))
    val reqStrb = Payload(Bits(cacheBytes bits))
    val reqData = Payload(Bits(cp.dCacheDataWidth bits))
    val reqThreadMap = Payload(Vec.fill(cp.threadNumPerWarp) {
      Flow(UInt(cacheAlignShift bits))
    })

    val isFirstReq, isLastReq = Payload(Bool())

    val in_ = new inNode.Area {
      immExt := this(IMM_I.value).asSInt.resize(cp.xlen)

      val strbPre =
        ((U(1) << pre.dataSize) - 1).asBits.resize(cacheBytes)
      for (i <- 0 until cp.threadNumPerWarp) {
        val fullAddr = (this(RS1.value, i).asUInt.intoSInt + immExt).asUInt.resize(cp.addrWidth)
        (this(lineIdx, i), this(addrOffsetInCache, i)) := fullAddr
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

    val coalesce = new coalesceCtrl.Area {
      val coalescedMask = Reg(Bits(cp.threadNumPerWarp bits)) init 0
      val firstReqIndex =
        OHToUInt(OHMasking.first(cp.threadMask & (~coalescedMask)))

      lineIdx := Vec((0 until cp.threadNumPerWarp).map(this(lineIdx, _)))(
        firstReqIndex
      )
      val hitMask = Vec(
        (0 until cp.threadNumPerWarp).map(this(lineIdx, _) === lineIdx)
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
        data.write(
          update.payload.bufIdx,
          update.payload.data,
          mask = update.payload.threadMask
        )
        when(nextThreadMask === 0) {
          state(update.payload.bufIdx) := State.VALID
        }
      }
    }

    reorderInAddr := rspDataBuf.push.payload.bufIdx
    val req = new reqNode.Area {
      val reqTag = memTagGen
      reqTag.isStore := pre.op === OPType.ST
      reqTag.bufIdx := Mux(
        isFirstReq,
        reorderInAddr,
        RegNextWhen(reorderInAddr, cond = this.isFiring && isFirstReq)
      )
      reqTag.threadMap := reqThreadMap

      this.driveTo(memIf(0).cmd) { (dst, _) =>
        dst.source := 0
        dst.mask := reqStrb
        dst.data := reqData
        when(pre.op === OPType.ST) {
          dst.setWrite()
        } otherwise {
          dst.setRead()
        }
        dst.address := lineIdx @@ U(0, cacheAlignShift bits)
        dst.length := cacheBytes - 1
        dst.context := reqTag.asBits
        dst.last := True
      }
    }

    val reorderIn = new reorderInCtrl.Area {
      val isLoadFirst = isFirstReq && pre.op === OPType.LD
      terminateWhen(!isLoadFirst)
      ignoreReadyWhen(!isLoadFirst)
      rspDataBuf.push.translateFrom(
        forkStream(cond = isLoadFirst, synchronous = true)
      ) { (dst, _) =>
        dst.threadMask := cp.threadMask
      }
    }

    val loadRsp = memIf(0).rsp.throwWhen(memIf(0).rsp.context.as(memTagGen).isStore)
    rspDataBuf.update.translateFrom(loadRsp.toFlow) { (dst, src) =>
      {
        val rspTag = src.context.as(memTagGen)
        dst.bufIdx := rspTag.bufIdx
        for (i <- 0 until cp.threadNumPerWarp) {
          dst.threadMask(i) := rspTag.threadMap(i).valid
          dst.data(i) := src.data(rspTag.threadMap(i).payload * 8, cp.xlen bits)
        }
      }
    }

    reorderOutAddr := rspDataBuf.pop.payload.bufIdx
    val reorderOut = new reorderOutCtrl.Area {
      val pop = joinStream(rspDataBuf.pop)
      RD.strb.setAll()
      for (i <- 0 until cp.threadNumPerWarp) {
        switch[UInt](pre.dataSize) {
          for (size <- Seq(1, 2, 4)) {
            is(size) {
              val value = pop.data(i)(0, size * 8 bits)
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
