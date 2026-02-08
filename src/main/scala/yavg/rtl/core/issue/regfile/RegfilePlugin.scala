package yavg.rtl.core.issue.regfile

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{Stream, StreamArbiterFactory, StreamDemux}
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.lib.pipeline.{ArbiterLink, DemuxLink, MuxLink, NoPayloadArea, TypedNode}
import yavg.rtl.misc.PipelineService

import scala.collection.mutable


trait RegfileService {
  def addSrcOperand(src:RegSrcOperand): Unit
  def addDstOperand(dst:RegDstOperand): Unit
  def getRegfileValue: Vec[Vec[Vec[Bits]]]

  def addWriteBackNode(priority:Int): TypedNode[WriteBackPayload]
  def addWriteBackNode(rd: RegDstOperand, priority: Int): TypedNode[NoPayloadArea]
}
