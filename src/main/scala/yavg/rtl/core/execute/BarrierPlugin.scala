package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.{OHMasking, OHToUInt}
import spinal.lib.misc.pipeline.{CtrlLink, Node, Payload}
import yavg.GlobalParam
import yavg.isa.Vortex
import yavg.isa.Vortex.{RS1, RS2}
import yavg.rtl.core.schedule.ScheduleService

class BarrierPlugin(gp:GlobalParam, barrierNum:Int) extends ExecutePlugin {
  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  val pre = during setup new Area{
    add(Vortex.BAR()).decode()
    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()

    setup()
  }

  val logic = during build new Area{
    val inNode, incNode, waitNode, outNode = new Node()

    inNode >> incNode >-> waitNode >> outNode >> pre.uwsNode

    val barrierCnts = Vec(Reg(UInt(log2Up(gp.warpNum + 1) bits)) init 0, barrierNum)
    val barrierMasks = Vec(Reg(Bits(gp.warpNum bits)) init 0, barrierNum)

    val barrierId = Payload(UInt(log2Up(barrierNum) bits))
    val barrierSize = Payload(UInt(log2Up(gp.warpNum + 1) bits))

    val inc = new incNode.Area{
      val rs1Values = Vec((0 until gp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until gp.threadNumPerWarp).map(this(RS2.value, _)))
      val lastActiveThreadId =  OHToUInt(OHMasking.last(this(gp.threadMask).asBools))
      val rs1Value = rs1Values(lastActiveThreadId)
      val rs2Value = rs2Values(lastActiveThreadId)
      barrierId := rs1Value.asUInt.resize(log2Up(barrierNum))
      barrierSize := rs2Value.asUInt.resize(log2Up(gp.warpNum + 1))

      when(this.isFiring){
        assert(rs1Value.asUInt < barrierNum, f"Barrier id must be less than barrier num ${barrierNum}")
        assert(rs2Value.asUInt <= gp.warpNum, f"Barrier size must be less than warp num ${gp.warpNum}")
        assert(rs2Value.asUInt > 0, "Barrier size must be greater than 0")
        barrierCnts(barrierId) := barrierCnts(barrierId) + 1
        barrierMasks(barrierId)(gp.warpId) := True
      }
    }

    val waitt = new waitNode.Area{
      pre.uwsNode.clearAll(this)
      when(this.isFiring) {
        when(barrierCnts(barrierId) === barrierSize) {
          pre.uwsNode.payloads.updateStalledWarps.mask := barrierMasks(barrierId)
          pre.uwsNode.payloads.updateStalledWarps.value := 0

          barrierCnts(barrierId) := U(0).resized
          barrierMasks(barrierId) := B(0).resized
        }
      }
    }
  }
}

