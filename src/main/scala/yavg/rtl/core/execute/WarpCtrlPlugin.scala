package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Riscv32
import yavg.isa.Riscv32.{RD, RS1, RS2}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.MaskedVec

class WarpCtrlPlugin (gp:GlobalParam) extends ExecutePlugin  {

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, TMC = newElement()
  }

  val pre = during setup new Area{
    val op = Payload(OPType())

    decodeDefault(op -> OPType.NONE)
    add(Riscv32.TMC()).decode(op -> OPType.TMC)

    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val rwNode = host[ScheduleService].addResumeWarpNode()

    setup()
  }


  val logic = during build new Area{

    val inNode, opNode, outNode = new Node()
    val uwsNode = pre.uwsNode
    val rwNode = pre.rwNode

    inNode >> opNode >-> outNode >>FK(synchronous = true)>> Seq(uwsNode, rwNode)

    val newActiveThreads = Payload(Bits(gp.threadNumPerWarp bits))

    val op = new opNode.Area{
      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val firstActiveThreadId =  OHToUInt(OHMasking.first(this(gp.threadMask).asBools))
      newActiveThreads := rs1Values(firstActiveThreadId).resize(gp.threadNumPerWarp)
    }

    val uws = new uwsNode.Area{
      uwsNode.updateActiveThreads.setAllInactive()
      uwsNode.updateActiveWarps.setAllInactive()
      uwsNode.updateWarpPcs.setAllInactive()
      uwsNode.updateStalledWarps.setAllInactive()

      switch(this(pre.op)){
        is(OPType.TMC){
          uwsNode.updateActiveThreads.setActive(gp.warpId)(_ := newActiveThreads)
          when(newActiveThreads === 0){
            uwsNode.updateActiveWarps.setActive(gp.warpId)(_ := False)
          }
        }
      }
    }

    val rw = new rwNode.Area{
      rwNode.resumeWarp := True
    }
  }
}
