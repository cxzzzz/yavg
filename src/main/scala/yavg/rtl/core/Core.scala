package yavg.rtl.core

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.Node
import yavg.GlobalParam
import yavg.rtl.core.decode.DecodePlugin
import yavg.rtl.core.execute.{Riscv32IntAluPlugin, WarpCtrlPlugin}
import yavg.rtl.core.fetch.FetchPlugin
import yavg.rtl.core.issue.IssuePlugin
import yavg.rtl.core.schedule.SchedulePlugin
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.{BusyPlugin, FiberComponent, PipelineBuilderPlugin, PipelineService}

class Core(gp: GlobalParam) extends FiberComponent{

  val schedule = new SchedulePlugin(gp)
  val fetch = new FetchPlugin(gp)
  val decode = new DecodePlugin(gp)
  val issue = new IssuePlugin(gp)

  val intAlu = new Riscv32IntAluPlugin(gp)
  val warpCtrl = new WarpCtrlPlugin(gp)
  val busy = new BusyPlugin


  val build = new PipelineBuilderPlugin {
    val logic = during build {
      schedule.tailNode >> fetch.headNode
      fetch.tailNode >> decode.headNode
      decode.tailNode >> issue.headNode

      issue.getOutNode(intAlu) >> intAlu.headNode
      issue.getOutNode(warpCtrl) >> warpCtrl.headNode
    }
  }

  host.asHostOf(schedule, fetch, decode, issue, intAlu, warpCtrl, build, busy)
}

object Core extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new Core(gp))
}