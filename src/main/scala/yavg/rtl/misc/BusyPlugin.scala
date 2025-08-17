package yavg.rtl.misc

import spinal.core.fiber.Fiber
import spinal.core.{Bool, Bundle, out}
import spinal.lib.misc.plugin.FiberPlugin

trait BusyService {
  def getBusy: Bool
}

class BusyPlugin extends FiberPlugin with BusyService{
  val io = new Bundle {
    val busy = out Bool()
  }

  override def getBusy: Bool = io.busy

  val logic = Fiber.check{
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
    val nodes = links.flatMap(link => link.ups ++ link.downs)
    io.busy := nodes.map(_.valid).reduce(_ || _)
  }
}
