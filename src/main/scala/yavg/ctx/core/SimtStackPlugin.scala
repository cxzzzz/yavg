package yavg.ctx.core

import yavg.GlobalParam
import yavg.ctx.StatefulContextPlugin

import scala.collection.mutable

class SimtStackPlugin[T](gp:GlobalParam) extends StatefulContextPlugin{
  val stacks = Array.fill(gp.threadNumPerWarp){
    new mutable.Stack[T]()
  }

  def reset(): Unit = {
    stacks.foreach(_.clear())
  }

  def getPushPtr(warpId:Int):Int = stacks(warpId).size

  def getPopPtr(warpId:Int):Int = stacks(warpId).size - 1

  def pop(warpId:Int): T = {
    stacks(warpId).pop()
  }
  def push(warpId:Int, value:T): Unit = {
    stacks(warpId).push(value)
  }
}
