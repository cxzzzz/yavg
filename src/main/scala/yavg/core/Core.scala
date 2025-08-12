package yavg.core

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.Node
import yavg.GlobalParam
import yavg.core.decode.DecodePlugin
import yavg.core.execute.Riscv32IntAluPlugin
import yavg.core.fetch.FetchPlugin
import yavg.core.issue.IssuePlugin
import yavg.core.schedule.SchedulePlugin
import yavg.misc.{FiberComponent, PipelineBuilderPlugin, PipelineService}
import yavg.lib.FiberPlugin

class Core(gp: GlobalParam) extends FiberComponent{

  val intAlu = new Riscv32IntAluPlugin(gp)
  val schedule = new SchedulePlugin(gp)
  val fetch = new FetchPlugin(gp)
  val decode = new DecodePlugin(gp)
  val issue = new IssuePlugin(gp)

  val build = new PipelineBuilderPlugin {
    val logic = during build {
      schedule.endNode >> fetch.startNode
      fetch.endNode >> decode.startNode
      decode.endNode >> issue.startNode
      issue.getOutNode(intAlu) >> intAlu.startNode
    }
  }

  host.asHostOf(schedule, fetch, decode, issue, intAlu, build)
}

object Core extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new Core(gp))
}