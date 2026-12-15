package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.{NodeApi, Payload}
import yavg.YavgCoreParam
import yavg.rtl.lib.pipeline.{PayloadArea, TypedNode}
import yavg.rtl.lib.{MaskedBits, MaskedVec}


case class BaseDcrs(xlen:Int) extends Bundle {
  val startupPC = UInt(xlen bits)
  val startupArg = Bits(xlen bits)
}

case class ResumeWarpPayload(cp: YavgCoreParam) extends PayloadArea{
  val updatePC = Payload(Flow(UInt(cp.pcWidth bits)))
}

case class UpdateWarpStatusPayload(cp: YavgCoreParam) extends PayloadArea{
  val updateActiveWarps = Payload(MaskedBits(cp.warpNum))
  val updateStalledWarps = Payload(MaskedBits(cp.warpNum))
  val updateWarpPcs = Payload(MaskedVec(UInt(cp.pcWidth bits), cp.warpNum))
  val updateActiveThreads = Payload(MaskedVec(Bits(cp.threadNumPerWarp bits), cp.warpNum))

  def clearAll(implicit node: NodeApi): Unit = {
    import node._
    updateActiveWarps.clearAll()
    updateStalledWarps.clearAll()
    updateWarpPcs.clearAll()
    updateActiveThreads.clearAll()
  }

}

case class WarpStatusIf(cp: YavgCoreParam) extends Bundle{
  val activeWarps = Bits(cp.warpNum bits)
  val stalledWarps = Bits(cp.warpNum bits)
  val warpPCs = Vec.fill(cp.warpNum){UInt(cp.pcWidth bits)}
  val activeThreads = Vec.fill(cp.warpNum){Bits(cp.threadNumPerWarp bits)}
}

trait ScheduleService {
  //def warpCtrlIf: WarpCtrlIf
  //def newWarpUnlockIf(prefix: String): WarpUnlockIf
  def addUpdateWarpStatusNode(): TypedNode[UpdateWarpStatusPayload]
  def addResumeWarpNode(): TypedNode[ResumeWarpPayload]
  def getWarpStatusIf: WarpStatusIf

  val baseDcrsIf: Stream[BaseDcrs]
}

object ScheduleService extends AreaRoot {
  /** Decoded flag indicating an instruction does not alter warp control state and may resume fetch early. */
  val earlyResume = Payload(Bool())

  /** In-flight token set once an instruction has already resumed its warp earlier in the pipeline. */
  val resumeDone = Payload(Bool())
}
