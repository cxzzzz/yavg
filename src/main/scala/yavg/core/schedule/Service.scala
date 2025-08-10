package yavg.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.Payload
import yavg.GlobalParam
import yavg.lib.pipeline.TypedNode
import yavg.lib.{MaskedBits, MaskedVec}


case class BaseDcrs(xlen:Int) extends Bundle {
  val startupAddr = UInt(xlen bits)
  val startupArg = Bits(xlen bits)
}



case class SetWarpStatusPayload(gp: GlobalParam) extends Area{
  val activeWarps = Payload(MaskedBits(gp.warpNum))
  val stalledWarps = Payload(MaskedBits(gp.warpNum))
  val warpPcs = Payload(MaskedVec(UInt(gp.pcWidth bits), gp.warpNum))
  val activeThreads = Payload(MaskedVec(Bits(gp.threadNumPerWarp bits), gp.warpNum))
}

case class GetWarpStatusIf(gp: GlobalParam) extends Bundle{
  val activeWarps = Bits(gp.warpNum bits)
  val stalledWarps = Bits(gp.warpNum bits)
  val warpPc = Vec.fill(gp.warpNum){UInt(gp.pcWidth bits)}
  val threadMasks = Vec.fill(gp.warpNum){Bits(gp.threadNumPerWarp bits)}
}

trait ScheduleService {
  //def warpCtrlIf: WarpCtrlIf
  //def newWarpUnlockIf(prefix: String): WarpUnlockIf
  def addSetWarpStatusNode(prefix: String): TypedNode[SetWarpStatusPayload]
  def addGetWarpStatusIf(prefix: String): GetWarpStatusIf
}
