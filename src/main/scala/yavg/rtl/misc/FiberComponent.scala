package yavg.rtl.misc

import spinal.core.Component
import yavg.lib.plugin.PluginHost

abstract class FiberComponent extends Component{
  val host = new PluginHost
}
