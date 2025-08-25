package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{RD, RS1, RS2}
import yavg.rtl.core.issue.IssueService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.StreamStack



class WarpDivergencePlugin (gp:GlobalParam) extends ExecutePlugin {

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, SPLIT , JOIN = newElement()
  }

  case class IPDOMItem(pcWidth:Int, threadNum:Int ) extends Bundle{
    val nextPC = UInt(pcWidth bits)
    val nextThreadMask = Bits(threadNum bits)
    val isLast = Bool()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(op -> OPType.NONE)
    add(Vortex.SPLIT()).decode(op -> OPType.SPLIT)
    add(Vortex.JOIN()).decode(op -> OPType.JOIN)
    //add(Vortex.PRED()).decode(op -> OPType.PRED)

    val rwNode = host[ScheduleService].addResumeWarpNode()
    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val wbNode = host[IssueService].addWriteBackNode(RD, 0)
    val warpStatusIf = host[ScheduleService].getWarpStatusIf

    setup()
  }


  val logic = during build new Area {

    val ipdomStacks = Seq.fill(gp.warpNum)(new StreamStack(IPDOMItem(gp.pcWidth, gp.threadNumPerWarp), depth = gp.threadNumPerWarp))
    val ipdomPushs = Vec(ipdomStacks.map(_.io.push))
    val ipdomPops = Vec(ipdomStacks.map(_.io.pop))
    val ipdomPushPtrs = Vec(ipdomStacks.map(_.io.pushPtr))
    val ipdomPopPtrs = Vec(ipdomStacks.map(_.io.popPtr))

    val inNode, opNode, outNode = new Node

    inNode >> opNode >-> outNode >>FK(synchronous = false)>> Seq(pre.uwsNode, pre.wbNode, pre.rwNode)

    val newTMask = Payload(Bits(gp.warpNum bits))

    val rs1Value, rs2Value = Payload(Bits(gp.xlen bits))
    val op = new opNode.Area {

      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      //val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))


      val push = cloneOf(ipdomStacks(0).io.push)
      StreamDemux(push, select = gp.warpId, portCount = gp.warpNum).lazyZip(ipdomStacks.map(_.io.push)).foreach(_ <> _)
      val pop = StreamMux(gp.warpId, ipdomStacks.map(_.io.pop))

      val pushPtr = Vec(ipdomStacks.map(_.io.pushPtr))(gp.warpId)
      val popPtr = Vec(ipdomStacks.map(_.io.popPtr))(gp.warpId)

      push.setIdle()
      pop.setBlocked()
      pre.uwsNode.payloads.clearAll(this)
      pre.rwNode.payloads.updatePC.setIdle()

      for(i <- 0 until gp.threadNumPerWarp){
        this(RD.value,i).assignDontCare()
      }
      this(RD.strb).assignDontCare()

      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))
      rs1Value := rs1Values(lastActiveThreadId)
      //rs2Value := rs2Values(lastActiveThreadId)

      val notPred = this(Vortex.SPLIT().IS_NEG).asBool
      val cond = rs1Value.asBools.map(_ ^ notPred).asBits().resize(gp.threadNumPerWarp)
      val thenTMask = gp.threadMask & cond
      val elseTMask = gp.threadMask & ~cond
      val hasThen = thenTMask.orR
      val hasElse = elseTMask.orR
      val isSplitDvg = hasThen && hasElse

      val thenPC = this(gp.pc) + gp.instrByte
      val elsePC = this(gp.pc) + gp.instrByte * 2


      val isJoinDvg = popPtr === rs1Value.asUInt

      switch(this(pre.op)){
        is(OPType.SPLIT) {

          push.valid := this.isFiring && isSplitDvg
          push.payload.nextPC := elsePC
          push.payload.isLast := False
          push.payload.nextThreadMask := elseTMask
          when(push.valid){
            assert(push.fire)
          }

          pre.rwNode.updatePC.valid := True
          pre.rwNode.updatePC.payload := Mux[UInt](hasThen, thenPC, elsePC)

          for(i <- 0 until gp.threadNumPerWarp){
            this(RD.value,i) := pushPtr.asBits.resized
          }
          this(RD.strb).setAll()

          when(isSplitDvg){
            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := thenTMask)
          }
        }

        is(OPType.JOIN) {
          when(isJoinDvg){
            when(pop.payload.isLast){ // pop , continue(not update pc)
              pop.ready := this.isFiring
              push.valid := False
            }otherwise { // if !pop.last ,then re push , goto else branch(update pc)
              pop.ready := this.isFiring
              push.valid := this.isFiring
              push.payload.nextThreadMask := pop.payload.nextThreadMask | gp.threadMask
              push.payload.nextPC := gp.pc
              push.payload.isLast := True

              pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := pop.payload.nextThreadMask)
              pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := pop.payload.nextPC)
            }
          }
        }
      }
    }
  }

}
