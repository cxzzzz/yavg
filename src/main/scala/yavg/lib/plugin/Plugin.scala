package yavg.lib.plugin

import spinal.lib.misc.plugin

trait PriorityHostable extends plugin.Hostable {
  var priority: Int = 0
  def withPriority(p: Int): this.type = {
    priority = p
    this
  }
}

trait Plugin extends PriorityHostable {
  var host : PluginHost = null
  override def setHost(h: plugin.PluginHost): Unit = {
    host = h.asInstanceOf[PluginHost]
    host.addService(this)
  }
}
