package yavg.emu.ctx.core
import yavg.emu.ctx.StatefulContextPlugin



import scala.collection.mutable.ArrayBuffer

class BarrierPlugin(barrierNum: Int) extends StatefulContextPlugin{
  private val barrierCounts = ArrayBuffer.fill(barrierNum)(0)
  private val barrierReadys = ArrayBuffer.fill(barrierNum)(false)

  // Independent lock object for each barrier to avoid global lock contention
  private val locks = Array.fill(barrierNum)(new Object)

  def arrive(barrierId: Int, size: Int): Unit = locks(barrierId).synchronized {
    assert(barrierReadys(barrierId) == false, s"Barrier $barrierId arrived while already ready")
    barrierCounts(barrierId) += 1
    if(barrierCounts(barrierId) == size) barrierReadys(barrierId) = true
  }

  def isReady(barrierId: Int): Boolean = locks(barrierId).synchronized {
    barrierReadys(barrierId)
  }

  def depart(barrierId: Int): Unit = locks(barrierId).synchronized {
    assert(barrierReadys(barrierId) == true, s"Barrier $barrierId departed while not ready")
    barrierCounts(barrierId) -= 1
    if(barrierCounts(barrierId) == 0){
      barrierReadys(barrierId) = false
    }
  }

  def reset(): Unit = {
    for(i <- 0 until barrierNum){
      locks(i).synchronized {
        barrierCounts(i) = 0
        barrierReadys(i) = false
      }
    }
  }
}
