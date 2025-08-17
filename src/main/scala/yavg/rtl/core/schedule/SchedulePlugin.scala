package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.Node
import spinal.lib.misc.plugin.FiberPlugin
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


  val warpStatusIf = new WarpStatusIf(gp)
  override def getWarpStatusIf = warpStatusIf

  val resumeWarpNodeArray = mutable.ArrayBuffer[TypedNode[ResumeWarpPayload]]()
  override def addResumeWarpNode() = {
    val node = new TypedNode(ResumeWarpPayload(gp))
    resumeWarpNodeArray.append(node)
    node
  }

  override def getBaseDcrsIf: BaseDcrs = io.baseDcrs

  override def headNodes(): Seq[Node] = Seq()
  override def tailNodes(): Seq[Node] = Seq(logic.outNode)

  val io = new Bundle {
    val baseDcrs = BaseDcrs(gp.xlen).asInput()
  }

  val logic = during build new Area {

    //configuration

    val activeWarps = Reg(Bits(gp.warpNum bits)) init 1
    val stalledWarps = Reg(Bits(gp.warpNum bits)) init 0
    val activeThreads = Vec.fill(gp.warpNum){Reg(Bits(gp.threadNumPerWarp bits)) init 0}
    activeThreads(0) init 1

    val warpPCs = Reg(Vec(UInt(gp.pcWidth bits), gp.warpNum))
    warpPCs(0) init io.baseDcrs.startupPC

    val selNode, outNode = new Node
    selNode >-> outNode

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
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateActiveWarps).mask, 0)).reduce((a, b) => a | b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateStalledWarps).mask, 0)).reduce((a, b) => a | b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateWarpPcs).mask, 0)).reduce((a, b) => a | b) === 0)
      assert(updateWarpStatusNodeArray.map(node => Mux[Bits](node.isFiring, node(node.updateActiveThreads).mask, 0)).reduce((a, b) => a | b) === 0)
    }

    for(resumeWarpNode <- resumeWarpNodeArray){
      when(resumeWarpNode.isFiring) {
        import resumeWarpNode._
        when(resumeWarpNode.valid){
          stalledWarps(gp.warpId) := False
        }
      }
      resumeWarpNode.ready := True
    }

    warpStatusIf.activeWarps := activeWarps
    warpStatusIf.warpPCs := warpPCs
    warpStatusIf.stalledWarps := stalledWarps
    warpStatusIf.activeThreads := activeThreads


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

    selNode.driveFrom(selStream){ case (node, nodata) => {
      node(pc) := warpPCs(selWid)
      node(warpId) := selWid
      node(threadMask) := activeThreads(selWid)
      //TODO: UUID logic???
      node(uuid) := 0
    }}

    //TODO: csr

    /*
    val active_warp_num = CountOne(active_warps)

    for(warpUnlockIf <- warpUnlockIfArray){
      when(warpUnlockIf.valid){
        stalled_warps(warpUnlockIf.payload.wid) := False
      }
    }

    // wspawn handling
    //val wspawn_wid: UInt = RegNext(warp_ctrl.wid, warp_ctrl.wspawn.valid) init 0
    val wspawn_ctrl = RegNextWhen(warp_ctrl.wspawn, warp_ctrl.wspawn.valid) initZero()
    when(wspawn_ctrl.valid && active_warp_num === 1){
      active_warps := active_warps | warp_ctrl.wspawn.payload.wmask
      for(idx <- 0 until wspawn_ctrl.wmask.getWidth){
        when(wspawn_ctrl.wmask(idx)){
          thread_masks(idx) := True
          warp_pcs(idx) := wspawn_ctrl.pc
        }
      }
      assert(stalled_warps(wspawn_ctrl.wid) === True)
      stalled_warps(wspawn_ctrl.wid) := 0
    }

    // tmc handling
    val tmc_ctrl = warp_ctrl.wspawn
    when(tmc_ctrl.valid){
      active_warps(tmc_ctrl.wid) := (tmc_ctrl.wmask != 0)
      thread_masks(tmc_ctrl.wid) := tmc_ctrl.wmask
      stalled_warps(tmc_ctrl.wid) := False
    }

    //split handing
    val split_ctrl = warp_ctrl.split
    when(split_ctrl.valid){
      when(split_ctrl.is_dvg){

      }
      active_warps(split_ctrl.wid) := (split_ctrl. != 0)
      thread_masks(split_ctrl.wid) := split_ctrl.wmask
      stalled_warps(split_ctrl.wid) := False
    }*/
  }

}