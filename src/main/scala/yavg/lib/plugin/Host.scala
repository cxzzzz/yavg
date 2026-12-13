package yavg.lib.plugin

import spinal.lib.misc.plugin

import scala.reflect.ClassTag


class PluginHost extends plugin.PluginHost {

  def remove[T: ClassTag](): Seq[T] = {
    val plugins = list[T]
    for(plugin <- plugins){
      val index = services.indexOf(plugin) 
      services.remove(index)
    }
    plugins.toSeq
  }

  def removeService[T](service:T){
    val index = services.indexOf(service)
    assert(index >= 0, s"Remove $service failed, not found")
    services.remove(index)
  }

  def resetHostOf[T <: Plugin](services: T*): Unit = {
    for(service <- services){
      service.resetHost()
    }
  }

  def replace[T: ClassTag](newService: T): Unit = {
    val oldPlugins = list[T]
    assert(oldPlugins.length == 1, s"Replace with $newService failed, found ${oldPlugins.length} plugins of type ${implicitly[ClassTag[T]].runtimeClass.getName}")
    val oldPlugin = oldPlugins.head
    val oldParent = oldPlugin match {
      case p: Plugin => p.parentPlugin
      case _         => None
    }
    if(oldPlugin.isInstanceOf[Plugin]){
      val op = oldPlugin.asInstanceOf[Plugin]
      oldParent.foreach(_.subservices -= op)
      op.resetHost()
    } else {
      removeService[T](oldPlugin)
    }
    if(newService.isInstanceOf[Plugin]){
      val np = newService.asInstanceOf[Plugin]
      oldParent.foreach { parent =>
        np.parentPlugin = Some(parent)
        parent.subservices += np
      }
      np.setHost(this)
    } else {
      addService(newService)
    }
  }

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
