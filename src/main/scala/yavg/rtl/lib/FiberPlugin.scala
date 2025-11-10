package yavg.rtl.lib

import spinal.core.ClassName
import spinal.lib.misc.plugin
import spinal.lib.misc.plugin.{Hostable, PluginHost}
import yavg.lib.plugin.PriorityHostable

class FiberPlugin extends plugin.FiberPlugin with PriorityHostable {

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
  }

  def addService[T](that: Seq[T]): Unit = that.foreach(addService(_))
}
