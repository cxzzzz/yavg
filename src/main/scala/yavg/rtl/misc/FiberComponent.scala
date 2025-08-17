package yavg.rtl.misc

import spinal.core.Component
import spinal.lib.misc.plugin.PluginHost

abstract class FiberComponent extends Component{
  val host = new PluginHost
}
