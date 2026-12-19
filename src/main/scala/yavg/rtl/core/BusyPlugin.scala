package yavg.rtl.core

import spinal.core.{Area, Bool, Bundle, False, out}
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin

trait BusyService {
  def getBusy: Bool
}

/** Capability trait for plugins with asynchronous off-pipeline work (e.g., decoupled stores). */
trait BusyContributor {
  def isBusy: Bool
}

class BusyPlugin extends FiberPlugin with BusyService {

  override def isolateComponent: Boolean = false

  override def getBusy: Bool = logic.io.busy

  val logic = during check new Area {
    val io = new Bundle {
      val busy = out Bool ()
    }
    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks())
    val nodes = links.flatMap(link => link.ups ++ link.downs).distinct
    val nodeBusys = nodes.map(n => if (n.component != null) n.component.rework(n.valid) else n.valid)
    val contribBusys = host.list[BusyContributor].map(_.isBusy)
    io.busy := (nodeBusys ++ contribBusys).reduceOption(_ || _).getOrElse(False)
  }
}
