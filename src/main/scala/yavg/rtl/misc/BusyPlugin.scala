package yavg.rtl.misc

import spinal.core.fiber.Fiber
import spinal.core.{Area, Bool, Bundle, out}
import yavg.rtl.lib.FiberPlugin

trait BusyService {
  def getBusy: Bool
}

class BusyPlugin extends FiberPlugin with BusyService{


  override def getBusy: Bool = logic.io.busy

  val logic = during check new Area{
    val io = new Bundle {
      val busy = out Bool()
    }
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
    val nodes = links.flatMap(link => link.ups ++ link.downs)
    io.busy := nodes.map(_.valid).reduce(_ || _)
  }
}
