package yavg.emu.ctx.core
import yavg.emu.ctx.StatefulContextPlugin

import spinal.core.sim.simFailure
import yavg.YavgCoreParam

import yavg.rtl.core.schedule.{ScheduleService, WarpStatusIf}

import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable

class ObservableVar[T](initialValue: T) {
  private var value: T = initialValue
  private var listeners: List[T => Unit] = Nil

  def addListener(listener: T => Unit): Unit = {
    listeners = listener :: listeners
  }

  def update(newValue: T, bySelf: Boolean = true): Unit = this.synchronized {
    if (value != newValue) {
      value = newValue
    }
    if(bySelf) listeners.foreach(_(value)) // 通知所有监听器
  }

  def get: T = this.synchronized {
    value
  }
}

class SchedulePlugin(cp:YavgCoreParam) extends StatefulContextPlugin {
  val activeWarps = Seq.fill(cp.warpNum){new ObservableVar(false)}
  val warpPCs = Seq.fill(cp.warpNum){new ObservableVar(0L)}
  val activeThreads = Seq.fill(cp.warpNum){Seq.fill(cp.threadNumPerWarp){new ObservableVar(false)}}
  private val isWarpPCsUpdated = mutable.Seq.fill(cp.warpNum){false}

  def setStartupPC(pc:Long) = {
    warpPCs.foreach(_.update(pc, bySelf = false))
  }

  def activeThreadMask(warpId: Int): Int =
    activeThreads(warpId).zipWithIndex.filter(_._1.get).map(p => 1 << p._2).sum

  for(warpId <- 0 until cp.warpNum){
    warpPCs(warpId).addListener((pc:Long) => {
      isWarpPCsUpdated(warpId) = true
    })
  }

  private val lock = new ReentrantLock()
  def enter():Unit = lock.lock()
  def exit():Unit = lock.unlock()

  def `yield`(): Unit = {
    assert(lock.isLocked)
    lock.unlock()
    Thread.`yield`()
    Thread.sleep(10)
    lock.lock()
  }

  override def reset(): Unit = {
    activeWarps.foreach(_.update(false))
    activeWarps(0).update(true)

    activeThreads.foreach(_.foreach(_.update(false)))
    activeThreads(0)(0).update(true)
    warpPCs.foreach(_.update(0L))

    for(warpId <- 0 until cp.warpNum){
      isWarpPCsUpdated(warpId) = false
    }
  }


  def tick(warpId:Int):Unit = {
    if(!isWarpPCsUpdated(warpId)) {
      warpPCs(warpId).update(warpPCs(warpId).get + cp.xlen / 8)
    }
    isWarpPCsUpdated(warpId) = false
  }
}
