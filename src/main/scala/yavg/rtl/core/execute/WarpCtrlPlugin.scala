package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{CountOne, OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{RD, RS1, RS2}
import yavg.rtl.core.schedule.ScheduleService

class WarpCtrlPlugin (gp:GlobalParam) extends ExecutePlugin  {

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, TMC, WSPAWN = newElement()
  }

  val pre = during setup new Area{
    val op = Payload(OPType())

    decodeDefault(op -> OPType.NONE)
    add(Vortex.TMC()).decode(op -> OPType.TMC)
    add(Vortex.WSPAWN()).decode(op -> OPType.WSPAWN)

    val defaultUwsNode, wspawnUwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val defaultRwNode, wspawnRwNode = host[ScheduleService].addResumeWarpNode()
    val warpStatusIf = host[ScheduleService].getWarpStatusIf

    setup()
  }


  val logic = during build new Area{

    val inNode, opNode, opPipeNode = new Node()
    val wspawnCtrlNode, wspawnOutNode, defaultOutNode = new Node()

    inNode >> opNode >-> opPipeNode >>DM((opPipeNode(pre.op) === OPType.WSPAWN).asUInt)>> Seq(defaultOutNode, wspawnCtrlNode)
    defaultOutNode >>FK(synchronous = true)>> Seq(pre.defaultUwsNode, pre.defaultRwNode)
    wspawnCtrlNode >>C()>> wspawnOutNode  >>FK(synchronous = true)>> Seq(pre.wspawnUwsNode, pre.wspawnRwNode)

    val rs1Value, rs2Value = Payload(Bits(gp.xlen bits))

    val op = new opNode.Area{
      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))

      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))
      rs1Value := rs1Values(lastActiveThreadId)
      rs2Value := rs2Values(lastActiveThreadId)
    }

    val wspawnCtrl = new wspawnCtrlNode.Area{
      val link = wspawnCtrlNode.down.asInstanceOf[CtrlLink]
      val activeWarpNum =  CountOne(pre.warpStatusIf.activeWarps)
      link.haltWhen(activeWarpNum =/= 1)
    }

    val wspawnUwsNode = pre.wspawnUwsNode
    val wspawnUws  = new wspawnUwsNode.Area{
      wspawnUwsNode.payloads.clearAll(this)

      val newActiveWarpMask = B(1) << rs1Value(0 until log2Up(gp.warpNum)).asUInt
      val newPC = (rs2Value >> 1).asUInt
      for(i <- 0 until gp.warpNum){
        when(gp.warpId =/= i){
          wspawnUwsNode.updateActiveWarps.setOne(i)(_ := newActiveWarpMask(i))
          when(newActiveWarpMask(i)) {
            wspawnUwsNode.updateWarpPcs.setOne(i)(_ := newPC.resized)
          }
        }
      }
    }
    pre.wspawnUwsNode(pre.wspawnRwNode.resumeWarp) := True

    val defaultUwsNode = pre.defaultUwsNode
    val defaultUws = new defaultUwsNode.Area{
      defaultUwsNode.payloads.clearAll(this)

      switch(this(pre.op)){
        is(OPType.TMC){
          defaultUwsNode.updateActiveThreads.setOne(gp.warpId)(_ := rs1Value.resized)
          when(rs1Value === 0){
            defaultUwsNode.updateActiveWarps.setOne(gp.warpId)(_ := False)
          }
        }
      }
    }
    pre.defaultRwNode(pre.defaultRwNode.resumeWarp) := True
  }
}
