package yavg.simulator

import yavg.GlobalParam

import scala.collection.mutable

class ObservableVar[T](initialValue: T) {
  private var value: T = initialValue
  private var listeners: List[T => Unit] = Nil

  def addListener(listener: T => Unit): Unit = {
    listeners = listener :: listeners
  }

  //def clearListeners(): Unit = {
  //  listeners = Nil
  //}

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


abstract class SimContext(val gp:GlobalParam) {
  val warpActives = Seq.fill(gp.warpNum){new ObservableVar(false)}
  val warpPCs = Seq.fill(gp.warpNum){new ObservableVar(0L)}
  val threadMasks = Seq.fill(gp.warpNum){Seq.fill(gp.threadNumPerWarp){new ObservableVar(false)}}
  val instrs = mutable.Map[Long, InstructionModel[this.type]]()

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

      if(warpActives(warpId).get){
        if(threadMasks(warpId).map(_.get).forall(_ == false)){
          warpActives(warpId).update(false)
        }
      }
    }
  }
}

