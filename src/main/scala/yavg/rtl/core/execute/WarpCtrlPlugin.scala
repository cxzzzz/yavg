package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{CountOne, OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.schedule.ScheduleService

class WarpCtrlPlugin (cp:YavgCoreParam) extends ExecutePlugin  {

  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val TMC, WSPAWN = newElement()
  }

  val pre = during setup new Area{
    val op = Payload(OPType())

    decodeDefault(ScheduleService.earlyResume -> False)
    add(Yavg.TMC()).decode(op -> OPType.TMC)
    add(Yavg.WSPAWN()).decode(op -> OPType.WSPAWN)

    val defaultUwsNode, wspawnUwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val defaultRwNode, wspawnRwNode = host[ScheduleService].addResumeWarpNode()
    val warpStatusIf = host[ScheduleService].getWarpStatusIf

    setup()
  }


  val logic = during build new Area{

    val inNode, opNode, opPipeNode = new Node()
    val wspawnCtrlNode, wspawnOutNode, wspawnPipeNode, defaultOutNode, defaultPipeNode = new Node()

    inNode >> opNode >-> opPipeNode >> DemuxL((opPipeNode(pre.op) === OPType.WSPAWN).asUInt) >> Seq(defaultOutNode, wspawnCtrlNode)
    defaultOutNode >-> defaultPipeNode >> ForkL(synchronous = true) >> Seq(pre.defaultUwsNode, pre.defaultRwNode)
    wspawnCtrlNode >> CtrlL() >> wspawnOutNode >-> wspawnPipeNode >> ForkL(synchronous = true) >> Seq(pre.wspawnUwsNode, pre.wspawnRwNode)

    val rs1Value, rs2Value = Payload(Bits(cp.xlen bits))

    val op = new opNode.Area{
      val rs1Values = Vec((0 until cp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until cp.threadNumPerWarp).map(this(RS2.value, _)))

      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(cp.threadMask).asBools))
      rs1Value := rs1Values(lastActiveThreadId)
      rs2Value := rs2Values(lastActiveThreadId)
    }

    val wspawnCtrl = new wspawnCtrlNode.Area{
      val link = wspawnCtrlNode.down.asInstanceOf[CtrlLink]
      val activeWarpNum =  CountOne(pre.warpStatusIf.activeWarps)
      link.haltWhen(activeWarpNum =/= 1)
      pre.wspawnUwsNode.payloads.clearAll(this)

      val newActiveWarpNum = rs1Value.asUInt
      when(this.isFiring){
        assert(newActiveWarpNum <= cp.warpNum, "newActiveWarpNum must less than cp.warpNum")
      }

      val newActiveWarpMask = ((U(1) << newActiveWarpNum(0 until log2Up(cp.warpNum+1))) - 1).asBits
      val newPC = rs2Value.asUInt
      for(i <- 0 until cp.warpNum){
        when(cp.warpId =/= i){
          pre.wspawnUwsNode.updateActiveWarps.setOne(i)(_ := newActiveWarpMask(i))
          when(newActiveWarpMask(i)) {
            pre.wspawnUwsNode.updateWarpPcs.setOne(i)(_ := newPC.resized)
            pre.wspawnUwsNode.updateActiveThreads.setOne(i)(_ := 1)
          }
        }
      }

      pre.wspawnRwNode.updatePC.setIdle()
    }

    val defaultOut = new defaultOutNode.Area{
      pre.defaultUwsNode.payloads.clearAll(this)
      pre.defaultRwNode.updatePC.setIdle()

      switch(this(pre.op)){
        is(OPType.TMC){
          pre.defaultUwsNode.updateActiveThreads.setOne(cp.warpId)(_ := rs1Value.resized)
          when(rs1Value === 0){
            pre.defaultUwsNode.updateActiveWarps.setOne(cp.warpId)(_ := False)
          }
        }
      }
    }
  }
}
