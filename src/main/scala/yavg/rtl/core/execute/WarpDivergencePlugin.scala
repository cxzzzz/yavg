package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{RD, RS1, RS2}
import yavg.rtl.core.issue.IssueService
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.StreamStack
import yavg.rtl.lib.pipeline.CtrlNode



class WarpDivergencePlugin (gp:GlobalParam) extends ExecutePlugin {

  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, SPLIT , JOIN = newElement()
  }

  case class IPDOMItem(pcWidth:Int, threadNum:Int) extends Bundle{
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

    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val warpStatusIf = host[ScheduleService].getWarpStatusIf

    setup()
  }


  val logic = during build new Area {

    val ipdomStacks = Seq.fill(gp.warpNum)(new StreamStack(IPDOMItem(gp.pcWidth, gp.threadNumPerWarp), depth = gp.threadNumPerWarp))

    val inNode, outNode = new Node
    val opNode = new CtrlNode

    inNode >> opNode >-> outNode >>FK(false)>> Seq(pre.uwsNode, pre.wbNode)

    //val rs1Value, rs2Value = Payload(Bits(gp.xlen bits))
    val op = new opNode.Area {

      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))
      val lastActiveThreadIdx =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))

      val stackPush = cloneOf(ipdomStacks(0).io.push)
      StreamDemux(stackPush, select = gp.warpId, portCount = gp.warpNum).lazyZip(ipdomStacks.map(_.io.push)).foreach(_ <> _)
      val stackPop = StreamMux(gp.warpId, ipdomStacks.map(_.io.pop))

      val stackOccupancy = Vec(ipdomStacks.map(_.io.occupancy))(gp.warpId)

      val stackPushFlow = Flow(IPDOMItem(gp.pcWidth, gp.threadNumPerWarp))
      stackPushFlow.toStream >> stackPush
      when(stackPushFlow.fire){
        assert(stackPush.fire)
      }
      stackPushFlow.setIdle()

      stackPop.setBlocked()
      pre.uwsNode.payloads.clearAll(this.down)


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
      val elsePC = rs2Values(lastActiveThreadIdx).asUInt

      switch(this(pre.op)) {

        is(OPType.SPLIT) {

          for (i <- 0 until gp.threadNumPerWarp) {
            when(this.isValid && gp.threadMask(i)) {
              assert(rs2Values(i).asUInt === elsePC, "the branch's else target divaricated")
            }
          }

          RD.strb.setAll()
          for(i<- 0 until gp.threadNumPerWarp){
            this(RD.value,i) := stackOccupancy.asBits.resized
          }

          when(hasThen && hasElse) { // create a new item
            translateIntoFlow(stackPushFlow) {
              (item) => {
                item.nextPC := elsePC
                item.isLast := False
                item.nextThreadMask := elseTMask
              }
            }
            when(this.isFiring) {
              assert(stackPush.fire, "stack push failed")
            }
          }
          pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := Mux[UInt](hasThen, thenPC, elsePC))
          pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := Mux[Bits](hasThen, thenTMask, elseTMask))
        }

        is(OPType.JOIN) {
          val rdPtr = rs1Values(lastActiveThreadIdx).asUInt
          when(this.isFiring){
            for(i <- 0 until gp.threadNumPerWarp){
              when(gp.threadMask(i)){
                assert(rs1Values(i).asUInt === rdPtr, "the branch's join target divaricated")
              }
            }
          }

          when(stackOccupancy =/= rdPtr && rdPtr.asSInt >= 0) { // isDvg
            when(this.isFiring){
              assert(rdPtr + 1 === stackOccupancy)
            }
            translateFromStream(stackPop)(popitem => {
              when(!popitem.isLast) {
                translateIntoFlow(stackPushFlow)(pushitem => {
                  pushitem.nextPC := gp.pc + gp.instrByte
                  pushitem.nextThreadMask := popitem.nextThreadMask | gp.threadMask
                  pushitem.isLast := True
                })
              }
              pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := popitem.nextThreadMask)
              pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := popitem.nextPC)
            })
          } otherwise {
            pre.uwsNode.updateActiveThreads.setOne(gp.warpId)(_ := gp.threadMask)
            pre.uwsNode.updateWarpPcs.setOne(gp.warpId)(_ := gp.pc + gp.instrByte)
          }
        }
      }

      pre.uwsNode.updateStalledWarps.setOne(gp.warpId)(_ := False)
    }
  }

}
