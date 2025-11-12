package yavg.rtl.core

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.Node
import yavg.GlobalParam
import yavg.rtl.core.decode.DecodePlugin
import yavg.rtl.core.execute.{CsrPlugin, CtrlFlowPlugin, ExecutePlugin, IntAluPlugin, LoadStorePlugin, WarpCtrlPlugin, WarpDivergencePlugin, BarrierPlugin}
import yavg.rtl.core.fetch.FetchPlugin
import yavg.rtl.core.issue.IssuePlugin
import yavg.rtl.core.issue.regfile.RegfileTracePlugin
import yavg.rtl.core.schedule.SchedulePlugin
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.{BusyPlugin, FiberComponent, PipelineBuilderPlugin, PipelineService}

class VortexCore(gp: GlobalParam) extends FiberComponent{

  val schedule = new SchedulePlugin(gp)
  val fetch = new FetchPlugin(gp)
  val decode = new DecodePlugin(gp)
  val issue = new IssuePlugin(gp)

  val intAlu = new IntAluPlugin(gp)
  val warpCtrl = new WarpCtrlPlugin(gp)
  val jump = new CtrlFlowPlugin(gp)
  val warpDvg = new WarpDivergencePlugin(gp)
  val loadStore = new LoadStorePlugin(gp)
  val busy = new BusyPlugin
  val csr = new  CsrPlugin(gp)
  val barrier = new BarrierPlugin(gp, gp.warpNum/2)

  val regfileTrace = new RegfileTracePlugin(gp).withPriority(100)

  val build = new PipelineBuilderPlugin {
    val logic = during build {
      schedule.tailNode >> fetch.headNode
      fetch.tailNode >> decode.headNode
      decode.tailNode >> issue.headNode

      host.list[ExecutePlugin].foreach{
        e => issue.getOutNode(e) >> e.headNode
      }
    }
  }

  host.asHostOf(schedule, fetch, decode, issue, intAlu, warpCtrl, jump, warpDvg, loadStore, csr, barrier, build, busy, regfileTrace)
}

object VortexCore extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new VortexCore(gp))
}