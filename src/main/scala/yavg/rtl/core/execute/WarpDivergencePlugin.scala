package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.IssueService
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.StreamStack



class WarpDivergencePlugin (cp:YavgCoreParam) extends ExecutePlugin {

  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val SPLIT, JOIN, PRED = newElement()
  }

  case class IPDOMItem(pcWidth:Int, threadNum:Int) extends Bundle{
    val nextPC = UInt(pcWidth bits)
    val nextThreadMask = Bits(threadNum bits)
    val isLast = Bool()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(ScheduleService.earlyResume -> False)
    add(Yavg.SPLIT()).decode(op -> OPType.SPLIT)
    add(Yavg.JOIN()).decode(op -> OPType.JOIN)
    add(Yavg.PRED()).decode(op -> OPType.PRED)

    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val warpStatusIf = host[ScheduleService].getWarpStatusIf

    setup()
  }


  val logic = during build new Area {

    val ipdomStacks = Seq.fill(cp.warpNum)(new StreamStack(IPDOMItem(cp.pcWidth, cp.threadNumPerWarp), depth = cp.threadNumPerWarp))

    val inNode, outNode = new Node
    val opCtrl = CtrlLink()

    inNode >> opCtrl >-> outNode >> ForkL(false) >> Seq(pre.uwsNode, pre.wbNode)

    //val rs1Value, rs2Value = Payload(Bits(cp.xlen bits))
    val op = new opCtrl.Area {

      val rs1Values = Vec((0 until cp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until cp.threadNumPerWarp).map(this(RS2.value, _)))
      val lastActiveThreadIdx =  OHToUInt(OHMasking.last(this(cp.threadMask).asBools))

      val stackPush = cloneOf(ipdomStacks(0).io.push)
      StreamDemux(stackPush, select = cp.warpId, portCount = cp.warpNum).lazyZip(ipdomStacks.map(_.io.push)).foreach(_ <> _)
      val stackPop = StreamMux(cp.warpId, ipdomStacks.map(_.io.pop))

      val stackOccupancy = Vec(ipdomStacks.map(_.io.occupancy))(cp.warpId)

      val stackPushFlow = Flow(IPDOMItem(cp.pcWidth, cp.threadNumPerWarp))
      stackPushFlow.toStream >> stackPush
      when(stackPushFlow.fire){
        assert(stackPush.fire)
      }
      stackPushFlow.setIdle()

      stackPop.setBlocked()
      pre.uwsNode.payloads.clearAll(this.down)


      for(i <- 0 until cp.threadNumPerWarp){
        this(RD.value,i).assignDontCare()
      }
      this(RD.strb).assignDontCare()

      val cond = rs1Values.map(_(0)).asBits
      val thenTMask = cp.threadMask & cond
      val elseTMask = cp.threadMask & ~cond
      val hasThen = thenTMask.orR
      val hasElse = elseTMask.orR

      val elsePC = rs2Values(lastActiveThreadIdx).asUInt

      switch(this(pre.op)) {

        is(OPType.SPLIT) {
          for (i <- 0 until cp.threadNumPerWarp) {
            when(this.isValid && cp.threadMask(i)) {
              assert(rs2Values(i).asUInt === elsePC, "the branch's else target divaricated")
            }
          }

          RD.strb.setAll()
          val isDvg = hasThen && hasElse
          for(i<- 0 until cp.threadNumPerWarp){
            this(RD.value,i) := isDvg.asBits.resized
          }

          when(isDvg) { // create a new item
            stackPushFlow.valid := down.isFiring
            stackPushFlow.nextPC := cp.pc + cp.instrByte
            stackPushFlow.isLast := False
            stackPushFlow.nextThreadMask := elseTMask
            when(down.isFiring) {
              assert(stackPush.fire, "stack push failed")
            }
          }
          pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := cp.pc + cp.instrByte)
          pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := Mux[Bits](hasThen, thenTMask, elseTMask))
        }

        is(OPType.JOIN) {
          val isDvg = rs1Values(lastActiveThreadIdx)(0)
          when(down.isFiring) {
            for (i <- 0 until cp.threadNumPerWarp) {
              when(cp.threadMask(i)) {
                assert(rs1Values(i)(0) === isDvg, "the branch's join target divaricated")
              }
            }
          }

          when(isDvg) { // isDvg
            when(up.isValid && !stackPop.valid) {
              haltIt()
            }
            stackPop.ready := up.isValid && down.isReady
            val popitem = stackPop.payload
            when(!popitem.isLast) {
              stackPushFlow.valid := down.isFiring
              stackPushFlow.nextPC := cp.pc + cp.instrByte
              stackPushFlow.nextThreadMask := popitem.nextThreadMask | cp.threadMask
              stackPushFlow.isLast := True
            }
            pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := popitem.nextThreadMask)
            pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := popitem.nextPC)
          } otherwise {
            pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := cp.threadMask)
            pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := cp.pc + cp.instrByte)
          }
        }

        is(OPType.PRED) {
          val isNeg = this(Yavg.PRED().NEG)(0)
          val predCond = Mux(isNeg, ~cond, cond)
          val nextTMask = cp.threadMask & predCond
          val fallbackTMask = rs2Values(lastActiveThreadIdx)(0 until cp.threadNumPerWarp)

          when(down.isFiring) {
            for (i <- 0 until cp.threadNumPerWarp) {
              when(cp.threadMask(i)) {
                assert(rs2Values(i)(0 until cp.threadNumPerWarp) === fallbackTMask, "pred fallback tmask divaricated")
              }
            }
            assert(fallbackTMask.orR, "pred fallback tmask must be non-zero")
          }

          pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := Mux(nextTMask.orR, nextTMask, fallbackTMask))
          pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := cp.pc + cp.instrByte)
        }
      }

      pre.uwsNode.updateStalledWarps.setOne(cp.warpId)(_ := False)
    }
  }

}
