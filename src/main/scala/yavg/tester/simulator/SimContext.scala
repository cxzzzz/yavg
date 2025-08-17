package yavg.tester.simulator

import yavg.GlobalParam
import yavg.tester.emulator.ICacheEmu
import yavg.tester.emulator.core.ScheduleEmu

import scala.collection.mutable


trait SimContext

trait BasicSimContext extends SimContext {
  val schedule: ScheduleEmu
  val iCache: ICacheEmu
}
