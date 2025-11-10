package yavg.lib.plugin

import spinal.lib.misc.plugin

import scala.reflect.ClassTag


class PluginHost extends plugin.PluginHost {

  override def apply[T: ClassTag]: T = {

    val plugins = list[T]
    val pluginsWithPriority = plugins.map(p => (p, p match {
      case p: PriorityHostable => p.priority
      case _ => 0
    }))
    val sortedPluginsWithPriority = pluginsWithPriority.sortBy(_._2).reverse

    sortedPluginsWithPriority.size match {
      case 0 => throw new Exception(s"No plugin found for ${implicitly[ClassTag[T]].runtimeClass.getName}")
      case 1 => sortedPluginsWithPriority.head._1
      case _ => {
        if(sortedPluginsWithPriority.head._2 != sortedPluginsWithPriority.tail.head._2){
          sortedPluginsWithPriority.head._1
        } else {
          throw new Exception(s"Multiple plugins with same priority found for ${implicitly[ClassTag[T]].runtimeClass.getName}")
        }
      }
    }
  }
}
