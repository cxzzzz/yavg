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
import yavg.rtl.lib.pipeline.CtrlNode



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

    val inNode, outNode = new Node
    val opNode = new CtrlNode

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

      val stackPushFlow = Flow(IPDOMItem(gp.pcWidth, gp.threadNumPerWarp))
      stackPushFlow.toStream >> stackPush
      when(stackPushFlow.fire){
        assert(stackPush.fire)
      }
      stackPushFlow.setIdle()

      stackPop.setBlocked()
      pre.uwsNode.payloads.clearAll(this.down)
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
            when(this.isValid && gp.threadMask(i)){
              assert(rs2Values(i).asUInt === elsePC, "the branch's else target divaricated")
            }
          }


          when(hasThen && hasElse) { // create a new item
            translateIntoFlow(stackPushFlow){
              (item) => {
                item.nextPC := elsePC
                item.isLast := False
                item.cnt := 0
                item.nextThreadMask := elseTMask
              }
            }
          } elsewhen(!stackEmpty) { // update cnt of the last item
            translateIntoFlow(stackPushFlow){
              (item) => {
                item := stackPop.payload
                item.cnt.allowOverride() := stackPop.payload.cnt + 1
              }
            }
            when(this.isFiring){
              assert(stackPush.cnt + 1 != 0, "branch depth overflow")
            }
            translateFromStream(stackPop)(_=>())
          }
          pre.rwNode.updatePC.valid := True
          pre.rwNode.updatePC.payload := Mux[UInt](hasThen, thenPC, elsePC)
          pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := Mux[Bits](hasThen, thenTMask, elseTMask))
        }

        is(OPType.JOIN) {
          when(!stackEmpty && stackPop.cnt === 0){ // real div branch
            when(stackPop.payload.isLast){ // pop , continue(not update pc)
              translateFromStream(stackPop)(_=>())
            } otherwise { // if !pop.last ,then re push , goto else branch(update pc)
              translateFromStream(stackPop)(_=>())
              translateIntoFlow(stackPushFlow){
                (item) => {
                  item.nextThreadMask := stackPop.payload.nextThreadMask | gp.threadMask
                  item.nextPC := gp.pc + gp.instrByte
                  item.cnt := 0
                  item.isLast := True
                }
              }
            }
            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := stackPop.payload.nextThreadMask)
            pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := stackPop.payload.nextPC)
          } elsewhen(!stackEmpty) { // update only when there are any item in stack
            translateFromStream(stackPop)(_=>())
            translateIntoFlow(stackPushFlow){
              (item) => {
                item := stackPop.payload
                item.cnt.allowOverride() := stackPop.payload.cnt - 1
              }
            }
          }
        }
      }
    }
  }

}
