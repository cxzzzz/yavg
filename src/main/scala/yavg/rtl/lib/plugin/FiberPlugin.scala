package yavg.rtl.lib.plugin

import spinal.core.fiber.{Fiber, Handle, Lock, RetainerGroup}
import spinal.core.{Area, BooleanPimped, ClassName, Component, OnCreateStack}
import yavg.lib.plugin.{Plugin, PluginHost}

import scala.collection.mutable
import scala.reflect.ClassTag

class FiberPlugin extends Area with Plugin{

  override def setHost(h: PluginHost): Unit = {
    pluginEnabled = true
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

  /** When `PluginHierarchy` is enabled on `SpinalConfig`, isolate this plugin's
    * elaborated hardware into its own child `Component` (nested under its parent
    * plugin's component if any). Override to `false` for glue/interconnect plugins.
    */
  def isolateComponent: Boolean = true

  private def parentComponent: Component = parentPlugin match {
    case Some(fp: FiberPlugin) => fp.targetComponent
    case _                     => host.rework { Component.current }
  }

  private lazy val pluginComponent: Component = parentComponent.rework {
    new PluginComponent(this.getName(), ClassName(this))
  }

  def targetComponent: Component =
    if (isolateComponent && PluginHierarchy.isEnabled) pluginComponent
    else parentComponent

  private def runInTarget[T](body: => T): T = pluginEnabled generate {
    hostLock.await()
    val onCreate = OnCreateStack.getOrElse(null)
    if (PluginHierarchy.isEnabled) {
      targetComponent.rework {
        OnCreateStack.set(onCreate)
        body
      }
    } else {
      host.rework {
        OnCreateStack.set(onCreate)
        body
      }
    }
  }

  val t = this

  def during = new {
    def init[T: ClassTag](body: => T): Handle[T] =
      spinal.core.fiber.Fiber(spinal.core.fiber.ElabOrderId.INIT)(runInTarget(body))

    def setup[T: ClassTag](body: => T): Handle[T] =
      spinal.core.fiber.Fiber setup runInTarget(body)

    def setupCallback(body: => Unit): Unit =
      spinal.core.fiber.Fiber.setupCallback(runInTarget(body))

    def build[T: ClassTag](body: => T): Handle[T] = {
      buildCount += 1
      spinal.core.fiber.Fiber build runInTarget {
        val ret = body
        buildCount -= 1
        if (buildCount == 0) {
          lockables.foreach(_().release())
        }
        ret
      }
    }

    def patch[T: ClassTag](body: => T): Handle[T] =
      spinal.core.fiber.Fiber patch runInTarget(body)

    def check[T: ClassTag](body: => T): Handle[T] =
      spinal.core.fiber.Fiber check runInTarget(body)
  }
}
