package yavg.rtl.core

import spinal.core.{Area, Bool, Bundle, out}
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin

trait BusyService {
  def getBusy: Bool
}

class BusyPlugin extends FiberPlugin with BusyService{

  override def isolateComponent: Boolean = false

  override def getBusy: Bool = logic.io.busy

  val logic = during check new Area{
    val io = new Bundle {
      val busy = out Bool()
    }
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
    val nodes = links.flatMap(link => link.ups ++ link.downs).distinct
    io.busy := nodes.map(n => if (n.component != null) n.component.rework(n.valid) else n.valid).reduce(_ || _)
  }
}
