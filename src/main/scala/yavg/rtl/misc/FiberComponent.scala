package yavg.rtl.misc

import spinal.core.Component
import yavg.lib.plugin.PluginHost
import yavg.rtl.lib.FiberPlugin

import scala.reflect.ClassTag

abstract class FiberComponent extends Component{
  val host = new PluginHost
  def addPlugin(plugin: FiberPlugin): this.type = {
    host.asHostOf( plugin)
    this
  }
  def addPlugins(plugins:Seq[FiberPlugin]): this.type = {
    plugins.foreach(addPlugin(_))
    this
  }
  def replacePlugin[T: ClassTag](plugin: T):this.type = {
    host.replace[T](plugin)
    this
  }
  def removePlugin(plugin: FiberPlugin): this.type = {
    host.resetHostOf(plugin)
    this
  }

  def apply[T : ClassTag] = host.apply[T]
}
