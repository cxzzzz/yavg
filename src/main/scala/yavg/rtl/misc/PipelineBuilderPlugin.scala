package yavg.rtl.misc

import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.{Builder, Node}
import spinal.lib.misc.plugin.FiberPlugin

class PipelineBuilderPlugin extends FiberPlugin with PipelineService {

  override def headNodes: Seq[Node] = ???
  override def tailNodes: Seq[Node] = ???
  override def outNodes: Seq[Node] = ???
  override def inNodes: Seq[Node] = ???

  val buildLink = Fiber.patch {
    Fiber.awaitCheck()
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
      .toSet.toSeq // to avoid duplicates
    Builder(links)
  }
}
