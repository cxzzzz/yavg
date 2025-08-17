package yavg.core.issue

import spinal.core._
import spinal.core.fiber.{Fiber, Handle, Lock, RetainerGroup}
import spinal.lib._
import spinal.lib.misc.pipeline.{Link, Node}
import yavg.GlobalParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.IssuePlugin
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.misc.{PipelineComponent, PipelineService}


class Issue(gp:GlobalParam) extends PipelineComponent {

  val issue = new IssuePlugin(gp)

  val pre = Fiber setup new Area{
    val src = RegSrcOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
    val dst = RegDstOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
    issue.addSrcOperand(src)
    issue.addDstOperand(dst)
    issue.addWriteBackNode(1).setName("wb")

    issue.addExecutor(new PipelineService {
      override def getLinks(): Seq[Link] = ???
      override def headNodes(): Seq[Node] = ???
      override def tailNodes(): Seq[Node] = ???
    }, _ => True)
  }

  override def plugins: Seq[FiberPlugin] = Seq(issue)//, issuehelper)

  override def outputNodes: Seq[Node] = Seq()
  override def inputNodes: Seq[Node] = issue.headNodes() ++ issue.wbNodes
  override def ios: Seq[()=>Data] = Seq()
  build()
}

object Issue extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new Issue(gp))
}
