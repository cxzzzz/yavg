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
    val wbNode = host[IssueService].addWriteBackNode(0)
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

    inNode >> opNode >-> outNode >>FK(synchronous = true)>> Seq(pre.uwsNode, pre.wbNode, pre.rwNode)

    val newTMask = Payload(Bits(gp.warpNum bits))

    val rs1Value, rs2Value = Payload(Bits(gp.xlen bits))
    val op = new opNode.Area {

      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))


      val push = ipdomPushs(gp.warpId)
      val pop = ipdomPops(gp.warpId)
      val pushPtr = ipdomPushPtrs(gp.warpId)
      val popPtr = ipdomPopPtrs(gp.warpId)

      push.setIdle()
      pop.setBlocked()
      pre.uwsNode.payloads.clearAll(this)
      pre.rwNode.payloads.updatePC.setIdle()

      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))
      rs1Value := rs1Values(lastActiveThreadId)
      rs2Value := rs2Values(lastActiveThreadId)

      switch(this(pre.op)){
        is(OPType.SPLIT) {
          val notPred = this(Vortex.SPLIT().IS_NEG).asBool
          val cond = rs2Value.asBools.map(_ ^ notPred).asBits().resize(gp.threadNumPerWarp)
          val thenTMask = gp.threadMask & cond
          val elseTMask = gp.threadMask & ~cond
          val hasThen = thenTMask.orR
          val hasElse = elseTMask.orR
          val isDvg = hasThen && hasElse

          val thenPC = this(gp.pc) + gp.instrByte
          val elsePC = this(gp.pc) + gp.instrByte * 2

          push.valid := this.isFiring && isDvg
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

          when(isDvg){
            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := thenTMask)
          }
        }

        is(OPType.JOIN) {
          val isDvg = popPtr === rs1Value.asUInt
          when(isDvg && !pop.payload.isLast){
              // if pop.last ,then re push , goto else branch(update pc)
              // else pop , continue(not update pc)
            pop.ready := this.isFiring
            push.valid := this.isFiring
            push.payload.nextThreadMask := pop.payload.nextThreadMask | gp.threadMask
            push.payload.nextPC := gp.pc
            push.payload.isLast := False

            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := pop.payload.nextThreadMask)
            pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := pop.payload.nextPC)
          }
        }
      }
    }
  }

}
