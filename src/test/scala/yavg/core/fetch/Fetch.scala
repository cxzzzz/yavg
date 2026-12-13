package yavg.core.fetch

import spinal.core._
import yavg.YavgCoreParam
import yavg.rtl.core.fetch.FetchPlugin
import yavg.rtl.lib.pipeline.PipelineBuilderPlugin
import yavg.rtl.lib.plugin.FiberComponent

class Fetch(cp:YavgCoreParam) extends FiberComponent {
  val fetch = new FetchPlugin(cp)
  val build = new PipelineBuilderPlugin

  addPlugins(Seq(fetch, build))
}

object Fetch extends App {
  val cp = YavgCoreParam()
  SpinalConfig().generateVerilog(new Fetch(cp))
}
