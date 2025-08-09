package yavg.core.issue

import spinal.core._
import spinal.core.fiber.{Fiber, Handle, Lock, RetainerGroup}
import spinal.lib._
import spinal.lib.misc.pipeline.{Link, Node}
import yavg.GlobalParam
import yavg.lib.PipelineComponent
import yavg.isa.{DstOperand, SrcOperand}
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin


class Issue(gp:GlobalParam) extends PipelineComponent {

  //class IssueHelperPlugin extends FiberPlugin {
  //  val pre = during setup new Area{

  //    val src = SrcOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
  //    val dst = DstOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
  //    issue.addSrcOperand(src)
  //    issue.addDstOperand(dst)
  //    issue.addWriteBackIf(1).setName("wb")

  //    issue.addExecutor(new PipelineService {
  //      override def getLinks(): Seq[Link] = ???
  //    }, _ => True)
  //  }
  //}
  //val issuehelper = new IssueHelperPlugin

  val issue = new IssuePlugin(gp)

  val pre = Fiber setup new Area{
    val src = SrcOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
    val dst = DstOperand(dataWidth = gp.xlen, addrWidth = log2Up(gp.gpRegisterNum))
    issue.addSrcOperand(src)
    issue.addDstOperand(dst)
    issue.addWriteBackIf(1).setName("wb")

    issue.addExecutor(new PipelineService {
      override def getLinks(): Seq[Link] = ???
      override def getInNodes(): Seq[Node] = ???
      override def getOutNodes(): Seq[Node] = ???

    }, _ => True)
  }

  override def plugins: Seq[FiberPlugin] = Seq(issue)//, issuehelper)
  override def ios: Seq[()=>Data] = issue.wbIfs.map(wb => (()=>slave(wb))).toSeq
  build()
}

object Issue extends App {
  val gp = GlobalParam()
  SpinalConfig().generateVerilog(new Issue(gp))
}
