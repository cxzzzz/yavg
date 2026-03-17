package yavg.emu.ctx

import yavg.lib.plugin.{Plugin, PluginHost}

abstract class StatefulContextPlugin extends Plugin {
  def reset(): Unit
}

class Context {
  val host = new PluginHost()
  def reset(): Unit = host.list[StatefulContextPlugin].foreach(_.reset())
}
