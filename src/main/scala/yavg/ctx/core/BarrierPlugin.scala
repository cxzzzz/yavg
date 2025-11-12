package yavg.ctx.core

import scala.collection.mutable.ArrayBuffer

class BarrierPlugin(barrierNum: Int) {
  private val barrierCounts = ArrayBuffer.fill(barrierNum)(0)
  private val barrierReadys = ArrayBuffer.fill(barrierNum)(false)
  def arrive(barrierId: Int, size: Int){
    assert(barrierReadys(barrierId) == false)
    barrierCounts(barrierId) += 1
    if(barrierCounts(barrierId) == size)barrierReadys(barrierId) = true
  }
  def isReady(barrierId: Int) = barrierReadys(barrierId)
  def depart(barrierId: Int): Unit = {
    assert(barrierReadys(barrierId) == true)
    barrierCounts(barrierId) -= 1
    if(barrierCounts(barrierId) == 0){
      barrierReadys(barrierId) = false
    }
  }

}
