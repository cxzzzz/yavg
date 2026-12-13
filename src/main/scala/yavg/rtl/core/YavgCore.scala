package yavg.rtl.core

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.Node
import yavg.YavgCoreParam
import yavg.rtl.core.decode.{DecodePlugin, DecoderService}
import yavg.rtl.core.execute.loadstore.SimpleLoadStorePlugin
import yavg.rtl.core.execute.{BarrierPlugin, CsrPlugin, CtrlFlowPlugin, ExecutePlugin, IntAluPlugin, IntDivPlugin, IntMulPlugin, WarpCtrlPlugin, WarpDivergencePlugin}
import yavg.rtl.core.fetch.{FetchPlugin, FetchService}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.rtl.core.issue.regfile.RegfileTracePlugin
import yavg.rtl.core.issue.scoreboard.BitmapWarpScoreboardPlugin
import yavg.rtl.core.schedule.{SchedulePlugin, ScheduleService}
import yavg.rtl.lib.pipeline.{PipelineBuilderPlugin, PipelineService}
import yavg.rtl.lib.plugin.{FiberComponent, FiberPlugin}

class YavgCore(val cp: YavgCoreParam) extends FiberComponent {
}

object YavgCore {
  def default (cp:YavgCoreParam)= {
    val core = new YavgCore(cp)

    val schedule = new SchedulePlugin(cp)
    val fetch = new FetchPlugin(cp)
    val decode = new DecodePlugin(cp)
    val issue = new IssuePlugin(cp, new BitmapWarpScoreboardPlugin(cp.gpRegisterNum))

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
    core.addPlugin(new IntAluPlugin(cp))
    core.addPlugin(new IntMulPlugin(cp))
    core.addPlugin(new IntDivPlugin(cp))
    core.addPlugin(new WarpCtrlPlugin(cp))
    core.addPlugin(new CtrlFlowPlugin(cp))
    core.addPlugin(new WarpDivergencePlugin(cp))
    core.addPlugin(new SimpleLoadStorePlugin(cp))
    core.addPlugin(new CsrPlugin(cp))
    core.addPlugin(new BarrierPlugin(cp, cp.warpNum / 2))

    // debug
    core.addPlugin(new BusyPlugin)
    core.addPlugin(new RegfileTracePlugin(cp).withPriority(100))

    core
  }
}
