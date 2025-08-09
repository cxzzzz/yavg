package yavg.core.issue

import spinal.core._
import spinal.core.fiber.Retainer
import spinal.lib.misc.pipeline._
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin

import scala.collection.mutable

trait DispatchService {
  def addExecutor(executor: PipelineService, cond: Node => Bool ):Unit
  def getOutNode(executor: PipelineService):Node
}

class DispatchPlugin extends FiberPlugin with PipelineService with DispatchService{

  val executorConds = mutable.LinkedHashMap[PipelineService, Node=> Bool]()
  val executorNodes = mutable.LinkedHashMap[PipelineService, Node]()

  override def addExecutor(executor: PipelineService, cond: Node => Bool): Unit = executorConds(executor) = cond
  override def getOutNode(executor: PipelineService): Node = executorNodes(executor)

  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = logic.outNodes

  val logic = during build new Area {

    val inNode, forkInNode = new Node
    val forkOutNodes, filterNodes , outNodes = Seq.fill(executorConds.size){new Node}

    val inLink = new DirectLink(inNode, forkInNode)
    val forkLink = new ForkLink(forkInNode, forkOutNodes)

    inNode >> forkInNode >>FK()>> forkOutNodes

    (forkOutNodes, filterNodes, outNodes).zipped.zipWithIndex foreach {
      case ((forkOutNode, filterNode, outNode), idx) =>
        forkOutNode >>C()>> filterNode >-> outNode

        val executor = executorConds.keys.toSeq(idx)
        val cond = executorConds(executor)
        filterNode.up.asInstanceOf[CtrlLink].throwWhen(!cond(filterNode))

        executorNodes(executor) = outNode
    }
  }
}
