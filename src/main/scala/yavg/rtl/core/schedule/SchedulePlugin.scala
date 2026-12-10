package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.Node
import yavg.rtl.lib.FiberPlugin
import yavg.YavgCoreParam
import yavg.rtl.lib.MaskedExt._
import yavg.rtl.lib.pipeline.TypedNode
import yavg.rtl.lib.MaskedVec
import yavg.rtl.misc.PipelineService

import scala.collection.mutable

class SchedulePlugin(cp: YavgCoreParam) extends FiberPlugin with ScheduleService with PipelineService{

  import cp._

  val setWarpStatusPayload = UpdateWarpStatusPayload(cp)
  val resumeWarpPayload = ResumeWarpPayload(cp)

  val updateWarpStatusNodeArray = mutable.ArrayBuffer[TypedNode[UpdateWarpStatusPayload]]()
  override def addUpdateWarpStatusNode() = {
    val node = new TypedNode(setWarpStatusPayload)
    updateWarpStatusNodeArray.append(node)
    node
  }

  override def getWarpStatusIf = pre.warpStatusIf

  val resumeWarpNodeArray = mutable.ArrayBuffer[TypedNode[ResumeWarpPayload]]()
  override def addResumeWarpNode() = {
    val node = new TypedNode(resumeWarpPayload)
    resumeWarpNodeArray.append(node)
    node
  }

  lazy val baseDcrsIf = host.rework {
    slave Stream(BaseDcrs(cp.xlen))
  }

  override def headNodes: Seq[Node] = Seq()
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  val pre = during setup new Area{
    val warpStatusIf = new WarpStatusIf(cp)
  }

  val logic = during build new Area {

    //configuration

    val activeWarps = Reg(Bits(cp.warpNum bits)) init 0
    val stalledWarps = Reg(Bits(cp.warpNum bits)) init 0
    val activeThreads = Vec.fill(cp.warpNum){Reg(Bits(cp.threadNumPerWarp bits)) init 0}

    val warpPCs = Reg(Vec(UInt(cp.pcWidth bits), cp.warpNum))

    baseDcrsIf.ready := activeThreads.asBits === 0
    when(baseDcrsIf.fire) {
      warpPCs(0) := baseDcrsIf.startupPC
      activeThreads(0) := 1
      activeWarps(0) := True
      stalledWarps := 0
    }

    val selNode, outNode = new Node
    selNode >-> outNode

    for(resumeWarpNode <- resumeWarpNodeArray){
      when(resumeWarpNode.isFiring) {
        import resumeWarpNode._
        when(resumeWarpNode.valid){
          stalledWarps(cp.warpId) := False
          when(resumeWarpNode.updatePC.valid){
            warpPCs(cp.warpId) := resumeWarpNode.updatePC.payload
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

    val uuidCtr = Reg(UInt(cp.uuidWidth bits)) init 0

    val selStream = new Stream(NoData())
    selStream.valid := selWidValid
    when(selStream.fire){
      stalledWarps(selWid) := True
      warpPCs(selWid) := warpPCs(selWid) + 4
      uuidCtr := (uuidCtr + 1).resized
    }

    selNode.driveFrom(selStream){ case (node, nodata) =>
      node(pc) := warpPCs(selWid)
      node(warpId) := selWid
      node(threadMask) := activeThreads(selWid)
      node(uuid) := uuidCtr
    }
  }
}
