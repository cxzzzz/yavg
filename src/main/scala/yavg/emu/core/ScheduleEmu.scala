package yavg.emu.core

import spinal.core.sim._
import yavg.GlobalParam
import yavg.rtl.core.schedule.{ScheduleService, WarpStatusIf}

import scala.collection.mutable
import scribe._

class ObservableVar[T](initialValue: T) {
  private var value: T = initialValue
  private var listeners: List[T => Unit] = Nil

  def addListener(listener: T => Unit): Unit = {
    listeners = listener :: listeners
  }

  def update(newValue: T): Unit = this.synchronized {
    if (value != newValue) {
      value = newValue
    }
    listeners.foreach(_(value)) // 通知所有监听器
  }

  def get: T = this.synchronized {
    value
  }
}

class ScheduleEmu(gp:GlobalParam) {
  val activeWarps = Seq.fill(gp.warpNum){new ObservableVar(false)}
  val warpPCs = Seq.fill(gp.warpNum){new ObservableVar(0L)}
  val activeThreads = Seq.fill(gp.warpNum){Seq.fill(gp.threadNumPerWarp){new ObservableVar(false)}}

  private val isWarpPCsUpdated = mutable.Seq.fill(gp.warpNum){false}
  for(warpId <- 0 until gp.warpNum){
    warpPCs(warpId).addListener((pc:Long) => {
      isWarpPCsUpdated(warpId) = true
    })
  }

  def tick():Unit = {
    for(warpId <- 0 until gp.warpNum){
      if(!isWarpPCsUpdated(warpId)) {
        warpPCs(warpId).update(warpPCs(warpId).get + gp.xlen / 8)
      }
      isWarpPCsUpdated(warpId) = false
    }
  }

  var hwWarpStatusIf: Option[WarpStatusIf] = None
  def setupCheck(scheduleService: ScheduleService): Unit = {
    hwWarpStatusIf = Some(scheduleService.getWarpStatusIf.simPublic())
  }
  def check(): Unit = {
    val hwActiveWarps = hwWarpStatusIf.get.activeWarps.toBigInt
    val hwWarpPCs = hwWarpStatusIf.get.warpPCs.map(_.toBigInt)
    for(warpId <- 0 until gp.warpNum){
      val hwWarpActive = (((hwActiveWarps >> warpId)  & 1) != 0)
      val swWarpActive = activeWarps(warpId).get

      if(hwWarpActive != swWarpActive) this.logger.error(s"warp $warpId active status error, hardware: ${hwWarpActive}, simulator: ${swWarpActive}")
      if(swWarpActive && hwWarpPCs(warpId) != warpPCs(warpId).get) this.logger.error(s"warp $warpId pc error, hardware: ${hwWarpPCs(warpId)}, simulator: ${warpPCs(warpId).get}")

      val hwThreadActives = hwWarpStatusIf.get.activeThreads(warpId).toBigInt
      for(threadId <- 0 until gp.threadNumPerWarp){
        val hwThreadActive = ((hwThreadActives >> threadId)  & 1) != 0
        val swThreadActive = activeThreads(warpId)(threadId).get
        if(swThreadActive != hwThreadActive) {
          //this.logger.error(s"warp $warpId thread $threadId active status error, hardware: ${hwThreadActive}, simulator: ${swThreadActive}")
          simFailure(s"warp $warpId thread $threadId active status error, hardware: ${hwThreadActive}, simulator: ${swThreadActive}")
        }
      }
    }
    this.logger.info("check schedule status pass")
  }
}
