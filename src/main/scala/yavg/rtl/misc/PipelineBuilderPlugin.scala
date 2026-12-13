package yavg.rtl.misc

import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.{Builder, Node}
import yavg.rtl.lib.{FiberPlugin, PluginHierarchy}
import yavg.rtl.lib.pipeline.HierarchicalBuilder

class PipelineBuilderPlugin extends FiberPlugin with PipelineService {

  override def isolateComponent: Boolean = false

  override def headNodes: Seq[Node] = ???
  override def tailNodes: Seq[Node] = ???

  val buildLink = during patch {
    Fiber.awaitCheck()
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
      .distinct // to avoid duplicates while preserving order
    if (PluginHierarchy.isEnabled) {
      HierarchicalBuilder(links)
    } else {
      Builder(links)
    }
  }
}
