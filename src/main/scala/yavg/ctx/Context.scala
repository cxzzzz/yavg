package yavg.ctx

import spinal.lib.misc.plugin.{Plugin, PluginHost}

abstract class StatefulContextPlugin {
  def reset(): Unit
}

class Context {
  val host = new PluginHost()
  def reset(): Unit = host.list[StatefulContextPlugin].foreach(_.reset())
}
