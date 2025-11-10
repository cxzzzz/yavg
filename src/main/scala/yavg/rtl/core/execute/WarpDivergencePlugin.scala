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

  case class IPDOMItem(pcWidth:Int, threadNum:Int) extends Bundle{
    val nextPC = UInt(pcWidth bits)
    val nextThreadMask = Bits(threadNum bits)
    val cnt = UInt(32 bits)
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

    inNode >> opNode >-> outNode >>FK(synchronous = false)>> Seq(pre.uwsNode, pre.rwNode)

    val newTMask = Payload(Bits(gp.warpNum bits))

    //val rs1Value, rs2Value = Payload(Bits(gp.xlen bits))
    val op = new opNode.Area {

      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))
      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))


      val stackPush = cloneOf(ipdomStacks(0).io.push)
      StreamDemux(stackPush, select = gp.warpId, portCount = gp.warpNum).lazyZip(ipdomStacks.map(_.io.push)).foreach(_ <> _)
      val stackPop = StreamMux(gp.warpId, ipdomStacks.map(_.io.pop))

      val stackEmpty = Vec(ipdomStacks.map(_.io.empty))(gp.warpId)
      val stackFull = Vec(ipdomStacks.map(_.io.full))(gp.warpId)

      //val pushPtr = Vec(ipdomStacks.map(_.io.pushPtr))(gp.warpId)
      //val popPtr = Vec(ipdomStacks.map(_.io.popPtr))(gp.warpId)

      stackPush.setIdle()
      stackPop.setBlocked()
      pre.uwsNode.payloads.clearAll(this)
      pre.rwNode.payloads.updatePC.setIdle()

      for(i <- 0 until gp.threadNumPerWarp){
        this(RD.value,i).assignDontCare()
      }
      this(RD.strb).assignDontCare()

      val cond = rs1Values.map(_(0)).asBits
      val thenTMask = gp.threadMask & cond
      val elseTMask = gp.threadMask & ~cond
      val hasThen = thenTMask.orR
      val hasElse = elseTMask.orR

      val thenPC = this(gp.pc) + gp.instrByte
      val elsePC = rs2Values(lastActiveThreadId).asUInt

      switch(this(pre.op)){
        is(OPType.SPLIT) {

          for(i <- 0 until gp.threadNumPerWarp){
            when(this.isFiring && gp.threadMask(i)){
              assert(rs2Values(i).asUInt === elsePC, "the branch's else target divaricated")
            }
          }

          when(hasThen && hasElse) { // create a new item
            stackPush.valid := this.isFiring
            stackPush.payload.nextPC := elsePC
            stackPush.payload.isLast := False
            stackPush.payload.cnt := 0
            stackPush.payload.nextThreadMask := elseTMask
            when(stackPush.valid){
              assert(stackPush.fire)
            }
          } otherwise { // update cnt of the last item
            stackPush.valid := this.isFiring && !stackEmpty  // update only when there are any item in stack
            stackPop.ready := stackPush.valid
            stackPush.payload := stackPop.payload
            stackPush.payload.cnt.allowOverride() := stackPop.payload.cnt + 1
            when(stackPush.valid){
              assert(stackPush.payload.cnt + 1 != 0, "branch depth overflow")
              assert(stackPush.fire)
              assert(stackPop.fire)
            }
          }
          pre.rwNode.updatePC.valid := True
          pre.rwNode.updatePC.payload := Mux[UInt](hasThen, thenPC, elsePC)
          pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := Mux[Bits](hasThen, thenTMask, elseTMask))
        }

        is(OPType.JOIN) {
          when(!stackEmpty && stackPop.cnt === 0){ // real div branch
            when(stackPop.payload.isLast){ // pop , continue(not update pc)
              stackPop.ready := this.isFiring
              stackPush.valid := False
            } otherwise { // if !pop.last ,then re push , goto else branch(update pc)
              stackPop.ready := this.isFiring
              stackPush.valid := this.isFiring
              stackPush.payload.nextThreadMask := stackPop.payload.nextThreadMask | gp.threadMask
              stackPush.payload.nextPC := gp.pc + gp.instrByte
              stackPush.payload.cnt := 0
              stackPush.payload.isLast := True
            }

            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := stackPop.payload.nextThreadMask)
            pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := stackPop.payload.nextPC)
          } otherwise {
            stackPush.valid := this.isFiring && !stackEmpty // update only when there are any item in stack
            stackPop.ready :=  stackPush.valid
            stackPush.payload := stackPop.payload
            stackPush.payload.cnt.allowOverride() := stackPop.payload.cnt - 1
            when(stackPush.valid){
              assert(stackPush.fire)
              assert(stackPop.fire)
            }
          }
        }
      }
    }
  }

}
