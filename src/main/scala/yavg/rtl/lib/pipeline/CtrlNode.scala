package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._

import scala.runtime.Nothing$


trait CtrlNodeApi extends CtrlApi with NodeBaseApi{

  override def isValid: Bool = up.isValid
  override def isReady: Bool = up.isReady
  override def isFiring: Bool = up.isFiring
  override def isMoving: Bool = up.isMoving
  override def isCancel: Bool = up.isCancel
  override def isCanceling: Bool = up.isCanceling

  override def valid: Bool = up.valid
  override def ready: Bool = up.ready
  override def cancel: Bool = up.cancel

  override def apply(subKeys: collection.Seq[Any]): Node.OffsetApi = down.apply(subKeys)
  override def apply[T <: Data](key: Payload[T], subKey: Any): T = down.apply(key, subKey)
  override def apply[T <: Data](that: Payload[T]): T = down.apply(that)
  override def apply(key: NamedTypeKey): Data = down.apply(key)

  override def insert[T <: Data](that: T): Payload[T] = down.insert(that)
  override implicit def stageablePiped2[T <: Data](stageable: Payload[T]): T = down.stageablePiped2(stageable)
  override def bundlePimper[T <: Bundle](stageable: Payload[T]) : Nothing = ???
  implicit def realBundlePimper[T <: Bundle](stageable: Payload[T]) = down.bundlePimper(stageable)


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

object CtrlNode {
  def apply(): CtrlNode = new CtrlNode()
}

class CtrlNode() extends CtrlLink(new Node,  new Node) with CtrlNodeApi{
  up.setCompositeName(this, "up")
  down.setCompositeName(this, "down")

  class Area extends super.Area with CtrlNodeApi
}
