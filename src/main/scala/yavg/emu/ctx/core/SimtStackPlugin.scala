package yavg.emu.ctx.core
import yavg.emu.ctx.StatefulContextPlugin

import yavg.YavgCoreParam


import scala.collection.mutable

class SimtStackPlugin[T](cp:YavgCoreParam) extends StatefulContextPlugin{
  private val stacks = Array.fill(cp.threadNumPerWarp){
    new mutable.Stack[T]()
  }

  def reset(): Unit = {
    stacks.foreach(_.clear())
  }

  def length(warpId:Int) = stacks(warpId).size

  def head(warpId:Int): T = stacks(warpId).head

  //def getPushPtr(warpId:Int):Int = stacks(warpId).size

  //def getPopPtr(warpId:Int):Int = stacks(warpId).size - 1

  def pop(warpId:Int): T = {
    stacks(warpId).pop()
  }
  def push(warpId:Int, value:T): Unit = {
    stacks(warpId).push(value)
  }
}
