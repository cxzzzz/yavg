package yavg.misc

import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin

trait PipelineService{
  def getLinks() : Seq[Link]
  def getInNodes() : Seq[Node]
  def getOutNodes() : Seq[Node]
  def getInNode = {
    val inNodes = getInNodes
    assert(inNodes.size == 1)
    inNodes.head
  }
  def getOutNode = {
    val outNodes = getOutNodes
    assert(outNodes.size == 1)
    outNodes.head
  }
}