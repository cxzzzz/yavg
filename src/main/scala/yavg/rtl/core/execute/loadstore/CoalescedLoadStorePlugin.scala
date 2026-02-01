package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.{Flow, OHMasking, OHToUInt, Stream, boolPimped, master}
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.GlobalParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{IMM_I, RD, RS1, RS2}
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.fetch.MemBusIf
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.pipeline.CtrlNode

case class CoalescedLoadStoreMemTag(bufDepth:Int, threadNumPerWarp:Int) extends Bundle{
  val fence = Bool()
  val bufIdx = UInt(log2Up(bufDepth) bits)
  val threadMask = Bits(threadNumPerWarp bits)
}

class CoalescedLoadStorePlugin(gp: GlobalParam, rspBufSize: Int) extends ExecutePlugin with LoadStoreService[LoadStoreMemFlags] {
  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, LD, ST, FENCE = newElement()
  }
  assert(((gp.dCacheDataWidth % gp.xlen) == 0) && isPow2(gp.dCacheDataWidth / gp.xlen) )

  val pre = during setup new Area{
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode, fenceRwNode = host[ScheduleService].addResumeWarpNode()

    val op = Payload(OPType())
    val dataSize = Payload(UInt(log2Up((gp.xlen / 8) + 1) bits))
    val signed = Payload(Bool())

    add(Yavg.LW()).decode(op -> OPType.LD, dataSize -> U(4), signed-> True)
    add(Yavg.LH()).decode(op -> OPType.LD, dataSize -> U(2), signed-> True)
    add(Yavg.LB()).decode(op -> OPType.LD, dataSize -> U(1), signed-> True)
    add(Yavg.LHU()).decode(op -> OPType.LD, dataSize -> U(2), signed-> False)
    add(Yavg.LBU()).decode(op -> OPType.LD, dataSize -> U(1), signed-> False)
    add(Yavg.SW()).decode(op -> OPType.ST, dataSize -> U(4))
    add(Yavg.SH()).decode(op -> OPType.ST, dataSize -> U(2))
    add(Yavg.SB()).decode(op -> OPType.ST, dataSize -> U(1))

    add(Yavg.FENCE()).decode(op -> OPType.FENCE, dataSize -> U(0))

    setup()
  }


  def memIf = logic.memIf

  val logic = during build new Area{
    val memIf = Vec.fill(1){master(MemBusIf(dataWidth = gp.dCacheDataWidth , addrWidth = gp.dCacheAddrWidth,
      flagsGen = new LoadStoreMemFlags(),
      tagGen = Bits((new CoalescedLoadStoreMemTag(rspBufSize, gp.threadNumPerWarp)).getBitsWidth bit)))}

    val inNode, coalesceNode,  reqNode, reorderInNode, reorderOutNode
    , outNode, preRwNode, preFenceRwNode = CtrlNode()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(gp.warpNum) bits)

    inNode >> ForkL(true) >> Seq(coalesceNode, preRwNode)
    preRwNode >> pre.rwNode

    coalesceNode >> ForkL(true) >> Seq(reqNode, reorderInNode)
    reorderInNode >>ReorderL(rspBufSize)(reorderInAddr, reorderOutAddr)>> reorderOutNode >> outNode >> pre.rwNode

    val immExt = Payload(SInt(gp.xlen bits))
    val addrOffsetInCache = Payload(UInt(log2Up(gp.dCacheDataWidth/8) bits))
    //val addrInCache = Payload(UInt(log2Up(gp.dCacheAddrWidth) bits))
    val addr = Payload(UInt(gp.xlen bits))
    val reqAddr = Payload(UInt(log2Up(gp.dCacheAddrWidth) bits))
    val reqStrb = Payload(Bits((1 << (gp.dCacheDataWidth/ 8)) bits))
    val reqData = Payload(Bits(gp.dCacheDataWidth bits))
    val reqThreadMask = Payload(Bits(gp.threadNumPerWarp bits))
    val isFirstReq, isLastReq = Payload(Bool())

    val in_ = new inNode.Area{
      immExt := this(IMM_I.value).asSInt.resize(gp.xlen)

      val strbPre = ((U(1) << pre.dataSize) - 1).asBits.resize(1<<(gp.dCacheDataWidth/8))
      for(i <- 0 until gp.threadNumPerWarp) {
        this(addr, i) := (this(RS1.value, i).asUInt.intoSInt + immExt).asUInt.resized
        this(addrOffsetInCache, i) := this(addr,i)(0 until log2Up(gp.dCacheDataWidth/8))
        this(reqAddr, i) := this(addr, i)(log2Up(gp.dCacheDataWidth/8) until gp.dCacheAddrWidth)
        this(reqStrb,i) := (strbPre |<< this(addrOffsetInCache, i))
        this(reqData, i) := this(RS2.value, i) << (8 * this(addrOffsetInCache, i))
        when(this.isFiring && gp.threadMask(i)){
          assert(this(addrOffsetInCache, i) % pre.dataSize === 0)
        }
      }
    }

    val preRw = new preRwNode.Area{
      pre.rwNode.updatePC.setIdle()
      terminateWhen(pre.op === OPType.FENCE)
    }

    val coalesce = new coalesceNode.Area {
      val coalescedMask = Reg(Bits(gp.threadNumPerWarp bits)) init 0
      val firstReqIndex = OHToUInt(OHMasking.first(gp.threadMask & (~coalescedMask)))
      reqAddr := this(reqAddr, firstReqIndex)
      val hitMask = Vec((0 until gp.threadNumPerWarp).map(this(reqAddr, _) === reqAddr)).asBits

      reqStrb := (0 until gp.threadNumPerWarp).map(i => Mux[Bits](hitMask(i), this(reqStrb, i), 0)).reduce(_ | _)
      reqData := (0 until gp.threadNumPerWarp).map(i => Mux[Bits](hitMask(i), this(reqData, i), 0)).reduce(_ | _)
      reqThreadMask := hitMask

      when(this.isFiring){
        assert(pre.op =/= OPType.FENCE, "fence is not supported")
      }

      isFirstReq := coalescedMask === 0
      isLastReq := (hitMask & coalescedMask) === gp.threadMask
      when(this.down.isFiring){
        when(isLastReq){
          coalescedMask := 0
        } otherwise {
          coalescedMask := coalescedMask | hitMask
        }
      }
      this.duplicateWhen(!isLastReq)
    }

    val rspDataBuf = new Area {
      object State extends SpinalEnum{
        val IDLE, WAIT_DATA, VALID = newElement()
      }
      val state = Vec.fill(rspBufSize){Reg(State()) init State.IDLE}
      val data = new Mem(Vec.fill(gp.xlen){Bits(gp.xlen bits)}, rspBufSize)
      val threadMask = Vec.fill(rspBufSize){Reg(Bits(gp.threadNumPerWarp bits) init 0)}

      class PushPayload extends Bundle {
        val threadMask = Bits(gp.threadNumPerWarp bits)
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val push = new Stream(new PushPayload)
      push.payload.bufIdx := OHToUInt(OHMasking.first(Vec(state.map(_ === State.IDLE)).asBits))
      when(push.fire){
        state(push.payload.bufIdx) := State.WAIT_DATA
        threadMask(push.payload.bufIdx) := push.payload.threadMask
      }


      class PopPayload extends Bundle {
        val data = Vec.fill(gp.threadNumPerWarp){Bits(gp.xlen bits)}
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val pop = new Stream(new PopPayload)
      pop.valid := state.map(_ === State.VALID).reduce(_ | _)
      pop.payload.bufIdx := OHToUInt(OHMasking.first(Vec(state.map(_ === State.VALID)).asBits))
      pop.payload.data := data.readAsync(pop.payload.bufIdx)
      when(pop.fire){
        assert(state(pop.payload.bufIdx) === State.WAIT_DATA)
        state(pop.payload.bufIdx) := State.IDLE
      }

      class UpdatePayload extends Bundle {
        val threadMask = Bits(gp.threadNumPerWarp bits)
        val data = Vec.fill(gp.threadNumPerWarp){Bits(gp.xlen bits)}
        val bufIdx = UInt(log2Up(rspBufSize) bits)
      }
      val update = new Flow(new UpdatePayload)
      when(update.fire){
        assert(state(update.payload.bufIdx) === State.WAIT_DATA)
        val nextThreadMask = threadMask(update.payload.bufIdx) & (~update.payload.threadMask)
        threadMask(update.payload.bufIdx) := nextThreadMask
        when(nextThreadMask === 0){
          state(update.payload.bufIdx) := State.VALID
          data.write(update.payload.bufIdx, update.payload.data, mask = update.payload.threadMask)
        }
      }
    }


    reorderInAddr := rspDataBuf.push.payload.bufIdx
    val req = new reqNode.Area {
      val reqTag = new CoalescedLoadStoreMemTag(rspBufSize, gp.threadNumPerWarp)
      reqTag.fence := pre.op === OPType.FENCE
      reqTag.bufIdx := reorderInAddr
      reqTag.threadMask := reqThreadMask

      memIf(0).req.payload.strb := reqStrb
      memIf(0).req.payload.data := reqData
      memIf(0).req.payload.write := pre.op === OPType.ST
      memIf(0).req.payload.addr := reqAddr
      memIf(0).req.payload.tag := reqTag.asBits
      memIf(0).req.payload.flags.fence := pre.op === OPType.FENCE
    }

    val reorderIn = new reorderInNode.Area{
      haltWhen(isFirstReq && pre.op === OPType.ST && !rspDataBuf.push.ready)
      throwWhen(!isFirstReq)
      rspDataBuf.push.valid := isFirstReq && this.isValid && pre.op === OPType.ST
      rspDataBuf.push.payload.threadMask := gp.threadMask
      when(this.isFiring && isFirstReq){
        assert(rspDataBuf.push.fire)
      }
    }

    reorderOutAddr := rspDataBuf.pop.payload.bufIdx
    val reorderOut = new reorderOutNode.Area{
      haltWhen(pre.op === OPType.ST && !rspDataBuf.pop.valid)
      rspDataBuf.pop.ready := pre.op === OPType.ST
      when(this.isFiring){
        assert(rspDataBuf.pop.fire)
        for(i <- 0 until gp.threadNumPerWarp){
          this(RD.value, i) := rspDataBuf.pop.payload.data(i)
        }
      }
    }
  }
}
