package yavg.core.issue.regfile

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{Stream, StreamArbiterFactory, StreamDemux}
import yavg.GlobalParam
import yavg.isa.SrcOperand
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin
import yavg.lib.pipeline.{ArbiterLink, DemuxLink, MuxLink}

import scala.collection.mutable

trait RegfileService {
  def addSrcOperand(src:SrcOperand): Unit
  def addWriteBackIf(priority:Int):WriteBackIf
}

case class WriteBackIfPayload(addrWidth:Int, dataWidth:Int, dataParal:Int, warpNum:Int) extends Bundle{
  val addr = UInt(addrWidth bits)
  val mask = Bits(dataParal bits)
  val strb = Bits(dataWidth/8 bits)
  val value = Vec.fill(dataParal){Bits(dataWidth bits)}
  val wid = UInt(log2Up(warpNum) bits)
}
case class WriteBackIf(addrWidth:Int, dataWidth:Int, dataParal:Int, warpNum:Int) extends Stream(WriteBackIfPayload(addrWidth, dataWidth, dataParal, warpNum))
