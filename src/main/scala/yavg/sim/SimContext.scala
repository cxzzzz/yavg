package yavg.sim

import yavg.GlobalParam
import yavg.emu.ICacheEmu
import yavg.emu.core.ScheduleEmu

import scala.collection.mutable


trait SimContext

trait BasicSimContext extends SimContext {
  val schedule: ScheduleEmu
  val iCache: ICacheEmu

  def reset(): Unit
}
