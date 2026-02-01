package yavg.rtl.core

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.Node
import yavg.GlobalParam
import yavg.rtl.core.decode.{DecodePlugin, DecoderService}
import yavg.rtl.core.execute.loadstore.SimpleLoadStorePlugin
import yavg.rtl.core.execute.{BarrierPlugin, CsrPlugin, CtrlFlowPlugin, ExecutePlugin, IntAluPlugin, WarpCtrlPlugin, WarpDivergencePlugin}
import yavg.rtl.core.fetch.{FetchPlugin, FetchService}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.rtl.core.issue.regfile.RegfileTracePlugin
import yavg.rtl.core.issue.scoreboard.BitmapWarpScoreboardPlugin
import yavg.rtl.core.schedule.{SchedulePlugin, ScheduleService}
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.{BusyPlugin, FiberComponent, PipelineBuilderPlugin, PipelineService}

class YavgCore extends FiberComponent {
}

object YavgCore {
  def default (gp:GlobalParam)= {
    val core = new YavgCore()

    val schedule = new SchedulePlugin(gp)
    val fetch = new FetchPlugin(gp)
    val decode = new DecodePlugin(gp)
    val issue = new IssuePlugin(gp, new BitmapWarpScoreboardPlugin(gp.gpRegisterNum))

    val build = new PipelineBuilderPlugin {
      setName("PipelineBuilderPlugin")
      val logic = during build {
        val schedule = host[ScheduleService with PipelineService]
        val fetch = host[FetchService with PipelineService]
        val decode = host[DecoderService with PipelineService]
        val issue = host[IssueService with PipelineService]

        schedule.tailNode >> fetch.headNode
        fetch.tailNode >> decode.headNode
        decode.tailNode >> issue.headNode

        host.list[ExecutePlugin].foreach {
          e => issue.getOutNode(e) >> e.headNode
        }
      }
    }

    //execute
    core.addPlugins(Seq(schedule, fetch, decode, issue, build))
    core.addPlugin(new IntAluPlugin(gp))
    core.addPlugin(new WarpCtrlPlugin(gp))
    core.addPlugin(new CtrlFlowPlugin(gp))
    core.addPlugin(new WarpDivergencePlugin(gp))
    core.addPlugin(new SimpleLoadStorePlugin(gp))
    core.addPlugin(new CsrPlugin(gp))
    core.addPlugin(new BarrierPlugin(gp, gp.warpNum / 2))

    // debug
    core.addPlugin(new BusyPlugin)
    core.addPlugin(new RegfileTracePlugin(gp).withPriority(100))

    core
  }
}
