package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._


trait CtrlNodeApi extends CtrlApi{
  def isFiring: Bool = up.isFiring
  def isMoving: Bool = up.isMoving
  override def isReady: Bool = up.isReady


  def translateIntoStream[T <: Data](that: Stream[T], synchronous: Boolean = true)(dataAssignment: (T) => Unit): Unit = {
    dataAssignment(that.payload)

    if(synchronous) {
      that.valid := this.up.isFiring
      when(!that.ready){
        haltIt()
      }
    } else {
      throw new NotImplementedError("asynchronous await not implemented")
    }
  }

  def translateIntoFlow[T <: Data](that: Flow[T], synchronous: Boolean = true)(dataAssignment: (T) => Unit): Unit = {
    dataAssignment(that.payload)

    if(synchronous) {
      that.valid := this.up.isFiring
    } else {
      throw new NotImplementedError("asynchronous await not implemented")
    }
  }

  def translateFromStream[T <: Data](that: Stream[T], synchronous: Boolean = true)(dataAssignment: (T) => Unit): Unit = {
    dataAssignment(that.payload)
    if(synchronous) {
      that.ready := this.up.isFiring
      when(!that.valid){
        haltIt()
      }
    } else {
      throw new NotImplementedError("asynchronous await not implemented")
    }
  }

  def translateFromFlow[T <: Data](that: Flow[T], synchronous: Boolean = true)(dataAssignment: (T) => Unit): Unit = {
    dataAssignment(that.payload)
    if(synchronous) {
      when(!that.valid){
        haltIt()
      }
      when(that.fire){
        assert(this.up.isFiring)
      }
    } else {
      throw new NotImplementedError("asynchronous await not implemented")
    }
  }
}

class CtrlNode() extends CtrlLink(new Node, new Node) with CtrlNodeApi {
  up.setCompositeName(this, "up")
  down.setCompositeName(this, "down")

  class Area extends super.Area with CtrlNodeApi

  //def await[T <: Data](that: Flow[T], synchronous: Boolean = true)(assignment: (T) => Unit): Unit = {
  //  assignment(that.payload)
  //  if(synchronous){
  //    that.valid := this.up.isFiring
  //  } else {
  //    throw new NotImplementedError("asynchronous await not implemented")
  //  }
  //}
}
