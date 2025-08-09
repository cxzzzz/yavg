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


class RegfilePlugin(gp:GlobalParam) extends FiberPlugin with RegfileService with PipelineService {

  val swwbIfs = mutable.ArrayBuffer[Seq[SingleWarpWriteBackIf]]()
  val wbDemuxs = mutable.ArrayBuffer[StreamDemux[WriteBackIfPayload]]()
  val wbIfs = mutable.ArrayBuffer[WriteBackIf]()

  override def getLinks(): Seq[Link] = Seq()

  val registerPlugins = Seq.fill(gp.warpNum){new SingleWarpRegfilePlugin(registerNum = gp.gpRegisterNum, dataWidth = gp.xlen, dataParal = gp.threadNumPerWarp, constValueMap = Map())}
  registerPlugins.foreach(addService(_))


  override def addSrcOperand(src: SrcOperand) = registerPlugins.foreach(_.addSrcOperand(src))

  override def addWriteBackIf(priority: Int): WriteBackIf  = {
    val wb = WriteBackIf(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen , dataParal = gp.threadNumPerWarp, warpNum = gp.warpNum)
    wbIfs.append(wb)
    val demux = new StreamDemux(WriteBackIfPayload(addrWidth = log2Up(gp.gpRegisterNum), dataWidth = gp.xlen , dataParal = gp.threadNumPerWarp, warpNum = gp.warpNum), gp.warpNum)
    wbDemuxs.append(demux)
    demux.io.input <> wb
    demux.io.select := wb.wid
    swwbIfs.append(host.list[SingleWarpRegfilePlugin].map(_.addWriteBackIf(priority)).toSeq)
    wb
  }

  val inNode, outNode = new Node

  val logic = during build new Area {
    val registerInNodes = registerPlugins.flatMap(_.getLinks().head.ups)
    val registerOutNodes = registerPlugins.flatMap(_.getLinks().head.downs)
    val demuxLink = new DemuxLink(inNode,registerInNodes)(inNode(gp.WID))
    val arbLink = new ArbiterLink()(registerOutNodes,outNode)
  }
}
