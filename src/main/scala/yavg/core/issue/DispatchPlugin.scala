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

  val executorConds = mutable.Map[PipelineService, Node=> Bool]()
  val executorNodes = mutable.Map[PipelineService, Node]()

  override def addExecutor(executor: PipelineService, cond: Node => Bool): Unit = executorConds(executor) = cond
  override def getOutNode(executor: PipelineService): Node = executorNodes(executor)
  override def getLinks(): Seq[Link] = Seq(logic.inLink, logic.forkLink) ++ logic.ctrlLinks ++ logic.outLinks

  override def getInNodes(): Seq[Node] = Seq(logic.inNode)
  override def getOutNodes(): Seq[Node] = logic.outNodes

  val logic = during build new Area {

    val inNode, forkInNode = new Node
    val forkOutNodes, filterNodes , outNodes = Seq.fill(executorConds.size){new Node}

    val inLink = new DirectLink(inNode, forkInNode)
    val forkLink = new ForkLink(forkInNode, forkOutNodes)

    val ctrlLinks = for(((executor, cond), idx) <- executorConds.zipWithIndex) yield {
      val up = forkOutNodes(idx)
      val down = filterNodes(idx)
      val ctrl = new CtrlLink(up, down).setPartialName(f"ctrlLink${idx}")
      ctrl.throwWhen(!cond(up), usingReady = true)
      ctrl
    }

    val outLinks = for(((executor, cond), idx) <- executorConds.zipWithIndex) yield{
      val up = filterNodes(idx)
      val down = outNodes(idx)
      executorNodes(executor) = down
      new StageLink(up, down).setPartialName(f"outLink${idx}")
    }
  }
}
