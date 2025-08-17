package yavg.rtl.core.issue.regfile

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{Stream, StreamArbiterFactory, StreamDemux}
import yavg.GlobalParam
import yavg.isa.RegSrcOperand
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.lib.pipeline.{ArbiterLink, DemuxLink, MuxLink, TypedNode}
import yavg.rtl.misc.PipelineService

import scala.collection.mutable


trait RegfileService {
  def addSrcOperand(src:RegSrcOperand): Unit
  def addWriteBackNode(priority:Int): TypedNode[WriteBackPayload]

  def getRegfileValue: Vec[Vec[Vec[Bits]]]
}
