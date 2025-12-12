package yavg.lib.plugin

import spinal.lib.misc.plugin
import scala.collection.mutable.ArrayBuffer

trait PriorityHostable extends plugin.Hostable {
  var priority: Int = 0
  def withPriority(p: Int): this.type = {
    priority = p
    this
  }
}

trait Plugin extends PriorityHostable {

  val subservices = ArrayBuffer[Any]()

  var host : PluginHost = null
  def setHost(h: PluginHost): Unit = {
    host = h.asInstanceOf[PluginHost]
    host.addService(this)
    subservices.foreach{
      case f:Plugin =>{
        f.setHost(h)
      }
      case s => h.addService(s)
    }
  }

  def setHost(h: plugin.PluginHost):Unit = setHost(h.asInstanceOf[PluginHost])

  def resetHost(): Unit = {
    host.removeService(this)
    subservices.foreach{
      case f:Plugin => f.resetHost()
      case s => host.removeService(s)
    }
    host = null
  }
}
