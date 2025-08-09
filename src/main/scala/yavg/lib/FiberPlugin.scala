package yavg.lib

import spinal.core.fiber.{Fiber, Handle, Lock, RetainerGroup}
import spinal.core.{Area, BooleanPimped, ClassName, OnCreateStack}
import spinal.lib.misc.plugin
import spinal.lib.misc.plugin.{Hostable, PluginHost}

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.reflect.ClassTag

class FiberPlugin extends plugin.FiberPlugin {

  override def setHost(h: PluginHost): Unit = {
    h.addService(this)
    subservices.foreach{
      case f:Hostable => f.setHost(h)
      case s => h.addService(s)
    }
    //subservices.foreach(h.addService)

    host = h
    if(!isNamed){
      this.setName(ClassName(this))
    }
    hostLock.release()
    println(s"${this.getName()} setHost")
  }

  def addService[T](that: Seq[T]): Unit = that.foreach(addService(_))
}

