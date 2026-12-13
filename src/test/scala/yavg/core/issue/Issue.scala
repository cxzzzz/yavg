package yavg.core.issue

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.misc.pipeline.{Link, Node}
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.scoreboard.BitmapWarpScoreboardPlugin
import yavg.rtl.core.issue.IssuePlugin
import yavg.rtl.lib.pipeline.{PipelineBuilderPlugin, PipelineService}
import yavg.rtl.lib.plugin.{FiberComponent, FiberPlugin}


class Issue(cp:YavgCoreParam) extends FiberComponent {

  val issue = new IssuePlugin(cp, new BitmapWarpScoreboardPlugin(cp.gpRegisterNum))
  val build = new PipelineBuilderPlugin

  val pre = Fiber setup new Area{
    val src = RegSrcOperand(dataWidth = cp.xlen, addrWidth = log2Up(cp.gpRegisterNum))
    val dst = RegDstOperand(dataWidth = cp.xlen, addrWidth = log2Up(cp.gpRegisterNum))
    issue.addSrcOperand(src)
    issue.addDstOperand(dst)
    issue.addWriteBackNode(1).setName("wb")

    issue.addExecutor(new PipelineService {
      override def getLinks(): Seq[Link] = ???
      override def headNodes(): Seq[Node] = ???
      override def tailNodes(): Seq[Node] = ???
    }, _ => True)
  }

  addPlugins(Seq(issue, build))
}

object Issue extends App {
  val cp = YavgCoreParam()
  SpinalConfig().generateVerilog(new Issue(cp))
}
