package yavg.core.fetch

import spinal.core._
import spinal.lib.misc.plugin.FiberPlugin
import yavg.GlobalParam
import yavg.rtl.core.fetch.FetchPlugin
import yavg.rtl.misc.PipelineComponent

class Fetch(gp:GlobalParam) extends PipelineComponent {
  val fetch = new FetchPlugin(gp)

  override def plugins: Seq[FiberPlugin] = Seq(fetch)
  override def outputNodes = Seq(fetch.logic.outNode)
  override def inputNodes = Seq(fetch.logic.inNode)
  override def ios: Seq[() => Data] = Seq()

  build()
}

object Fetch extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new Fetch(gp))
}
