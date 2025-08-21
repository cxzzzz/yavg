package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.NodeApi
import yavg.GlobalParam
import yavg.rtl.lib.pipeline.{PayloadArea, TypedNode}
import yavg.rtl.lib.{MaskedBits, MaskedVec}


case class BaseDcrs(xlen:Int) extends Bundle {
  val startupPC = UInt(xlen bits)
  val startupArg = Bits(xlen bits)
}

case class ResumeWarpPayload(gp: GlobalParam) extends PayloadArea{
  val updatePC = Payload(Flow(UInt(gp.pcWidth bits)))
}

case class UpdateWarpStatusPayload(gp: GlobalParam) extends PayloadArea{
  val updateActiveWarps = Payload(MaskedBits(gp.warpNum))
  val updateStalledWarps = Payload(MaskedBits(gp.warpNum))
  val updateWarpPcs = Payload(MaskedVec(UInt(gp.pcWidth bits), gp.warpNum))
  val updateActiveThreads = Payload(MaskedVec(Bits(gp.threadNumPerWarp bits), gp.warpNum))

  def clearAll(implicit node: NodeApi): Unit = {
    import node._
    updateActiveWarps.clearAll()
    updateStalledWarps.clearAll()
    updateWarpPcs.clearAll()
    updateActiveThreads.clearAll()
  }

}

case class WarpStatusIf(gp: GlobalParam) extends Bundle{
  val activeWarps = Bits(gp.warpNum bits)
  val stalledWarps = Bits(gp.warpNum bits)
  val warpPCs = Vec.fill(gp.warpNum){UInt(gp.pcWidth bits)}
  val activeThreads = Vec.fill(gp.warpNum){Bits(gp.threadNumPerWarp bits)}
}

trait ScheduleService {
  //def warpCtrlIf: WarpCtrlIf
  //def newWarpUnlockIf(prefix: String): WarpUnlockIf
  def addUpdateWarpStatusNode(): TypedNode[UpdateWarpStatusPayload]
  def addResumeWarpNode(): TypedNode[ResumeWarpPayload]
  def getWarpStatusIf: WarpStatusIf

  def getBaseDcrsIf: BaseDcrs
}
