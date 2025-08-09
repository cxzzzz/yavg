package yavg.misc

import spinal.lib.misc.pipeline.Link
import spinal.lib.misc.plugin.FiberPlugin

trait PipelineService{
  def getLinks() : Seq[Link]
}