package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.Node
import yavg.rtl.lib.FiberPlugin
import yavg.GlobalParam
import yavg.rtl.lib.MaskedExt._
import yavg.rtl.lib.pipeline.TypedNode
import yavg.rtl.lib.MaskedVec
import yavg.rtl.misc.PipelineService

import scala.collection.mutable

class SchedulePlugin(gp: GlobalParam) extends FiberPlugin with ScheduleService with PipelineService{

  import gp._

  val setWarpStatusPayload = UpdateWarpStatusPayload(gp)

  val updateWarpStatusNodeArray = mutable.ArrayBuffer[TypedNode[UpdateWarpStatusPayload]]()
  override def addUpdateWarpStatusNode() = {
    val node = new TypedNode(setWarpStatusPayload)
    updateWarpStatusNodeArray.append(node)
    node
  }

  override def getWarpStatusIf = pre.warpStatusIf

  val resumeWarpNodeArray = mutable.ArrayBuffer[TypedNode[ResumeWarpPayload]]()
  override def addResumeWarpNode() = {
    val node = new TypedNode(ResumeWarpPayload(gp))
    resumeWarpNodeArray.append(node)
    node
  }

  override def getBaseDcrsIf: BaseDcrs = logic.io.baseDcrs

  override def headNodes: Seq[Node] = Seq()
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  val pre = during setup new Area{
    val warpStatusIf = new WarpStatusIf(gp)
  }

  val logic = during build new Area {


    val io = new Bundle {
      val baseDcrs = BaseDcrs(gp.xlen).asInput()
    }

    //configuration

    val activeWarps = Reg(Bits(gp.warpNum bits)) init 1
    val stalledWarps = Reg(Bits(gp.warpNum bits)) init 0
    val activeThreads = Vec.fill(gp.warpNum){Reg(Bits(gp.threadNumPerWarp bits)) init 0}
    activeThreads(0) init 1

    val warpPCs = Reg(Vec(UInt(gp.pcWidth bits), gp.warpNum))
    warpPCs(0) init io.baseDcrs.startupPC

    val selNode, outNode = new Node
    selNode >-> outNode

    for(resumeWarpNode <- resumeWarpNodeArray){
      when(resumeWarpNode.isFiring) {
        import resumeWarpNode._
        when(resumeWarpNode.valid){
          stalledWarps(gp.warpId) := False
          when(resumeWarpNode.updatePC.valid){
            warpPCs(gp.warpId) := resumeWarpNode.updatePC.payload
          }
        }
      }
      resumeWarpNode.ready := True
    }

    for (updateWarpStatusNode <- updateWarpStatusNodeArray) {
      when(updateWarpStatusNode.isFiring) {
        import updateWarpStatusNode._
        activeWarps.assignFromMaskedData(updateWarpStatusNode.updateActiveWarps)
        stalledWarps.assignFromMaskedData(updateWarpStatusNode.updateStalledWarps)
        warpPCs.assignFromMaskedData(updateWarpStatusNode.updateWarpPcs)
        activeThreads.assignFromMaskedData(updateWarpStatusNode.updateActiveThreads)
      }
      updateWarpStatusNode.ready := True
    }

    if(updateWarpStatusNodeArray.size > 1) {
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateActiveWarps).mask, 0)).reduce((a, b) => a & b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateStalledWarps).mask, 0)).reduce((a, b) => a & b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateWarpPcs).mask, 0)).reduce((a, b) => a & b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateActiveThreads).mask, 0)).reduce((a, b) => a & b) === 0)
    }


    pre.warpStatusIf.activeWarps := activeWarps
    pre.warpStatusIf.warpPCs := warpPCs
    pre.warpStatusIf.stalledWarps := stalledWarps
    pre.warpStatusIf.activeThreads := activeThreads


    val readyWarps = activeWarps & ~stalledWarps
    val maskedReadyWarps = OHMasking.first(readyWarps)
    val selWid = OHToUInt(maskedReadyWarps)
    val selWidValid = readyWarps =/= 0

    val selStream = new Stream(NoData())
    selStream.valid := selWidValid
    when(selStream.fire){
      stalledWarps(selWid) := True
      warpPCs(selWid) := warpPCs(selWid) + 4
    }

    selNode.driveFrom(selStream){ case (node, nodata) =>
      node(pc) := warpPCs(selWid)
      node(warpId) := selWid
      node(threadMask) := activeThreads(selWid)
      //TODO: UUID logic???
      node(uuid) := 0
    }
  }
}