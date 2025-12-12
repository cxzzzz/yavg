package yavg.rtl.lib

import spinal.core.fiber.{Fiber, Handle, Lock, RetainerGroup}
import spinal.core.{Area, BooleanPimped, ClassName, OnCreateStack}
import spinal.lib.misc.plugin
import yavg.lib.plugin.{PriorityHostable, PluginHost}
import yavg.lib.plugin.Plugin

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.reflect.ClassTag

class FiberPlugin extends Area with Plugin{

  override def setHost(h: PluginHost): Unit = {
    super.setHost(h)
    if(!isNamed){
      this.setName(ClassName(this))
    }
    hostLock.release()
  }

  override def resetHost(): Unit = {
    super.resetHost()
    pluginEnabled = false
  }

  def addService[T](that: Seq[T]): Unit = that.foreach(addService(_))

  this.setName(ClassName(this))
  def withPrefix(prefix: String) = setName(prefix + "_" + ClassName(this))

  def retains(that: Seq[Any]) = RetainerGroup(that)
  def retains(head: Any, tail: Any*) = RetainerGroup(head +: tail)


  var pluginEnabled = true
  val hostLock = Lock().retain()

  def addService[T](that : T) : T = {
    subservices += that
    that
  }

  def awaitBuild() = Fiber.awaitBuild()

  val lockables = mutable.LinkedHashSet[() => Lock]()
  def buildBefore(l : => Lock): Unit = {
    if (lockables.isEmpty) {
      spinal.core.fiber.Fiber.setupCallback {
        val things = lockables.map(_())
        things.foreach(_.retain())
        if (buildCount == 0) {
          during build{}
        }
      }
    }
    lockables += (() => l)
  }

  def setupRetain(l: => Lock): Unit = {
    spinal.core.fiber.Fiber.setupCallback {
      l.retain()
    }
  }

  var buildCount = 0

  val t = this

  def during = new {
    def setup[T: ClassTag](body: => T): Handle[T] = spinal.core.fiber.Fiber setup {
      pluginEnabled generate {
        hostLock.await()
        val onCreate = OnCreateStack.getOrElse(null)
        host.rework {
          OnCreateStack.set(onCreate)
          body
        }
      }
    }


    def build[T: ClassTag](body: => T): Handle[T] = {
      buildCount += 1
      spinal.core.fiber.Fiber build {
        pluginEnabled generate {
          hostLock.await()
          val onCreate = OnCreateStack.getOrElse(null)
          val ret = host.rework{
            OnCreateStack.set(onCreate)
            body
          }
          buildCount -= 1
          if (buildCount == 0) {
            lockables.foreach(_().release())
          }
          ret
        }
      }
    }

    def patch[T: ClassTag](body: => T): Handle[T] = {
      spinal.core.fiber.Fiber patch {
        pluginEnabled generate {
          hostLock.await()
          val onCreate = OnCreateStack.getOrElse(null)
          val ret = host.rework{
            OnCreateStack.set(onCreate)
            body
          }
          ret
        }
      }
    }

    def check[T: ClassTag](body: => T): Handle[T] = {
      spinal.core.fiber.Fiber check {
        pluginEnabled generate {
          hostLock.await()
          val onCreate = OnCreateStack.getOrElse(null)
          val ret = host.rework{
            OnCreateStack.set(onCreate)
            body
          }
          ret
        }
      }
    }

  }
}
