package yavg.emu.core

import yavg.GlobalParam

import scala.collection.mutable

class SimtStackEmu[T](gp:GlobalParam) {
  val stacks = Array.fill(gp.threadNumPerWarp){
    new mutable.Stack[T]()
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
