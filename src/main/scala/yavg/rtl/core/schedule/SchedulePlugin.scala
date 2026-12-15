package yavg.rtl.core.schedule

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.YavgCoreParam
import yavg.rtl.core.issue.InstrBufferService
import yavg.rtl.lib.MaskedExt._
import yavg.rtl.lib.pipeline.{PipelineService, TypedNode}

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
        stalledWarps(cp.warpId) := False
        when(resumeWarpNode.updatePC.valid){
          warpPCs(cp.warpId) := resumeWarpNode.updatePC.payload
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

    val ibufCreditOpt = host.get[InstrBufferService].filter(_.depth > 0).map { ibufSvc =>
      assert(
        ibufSvc.popFireMask.getWidth == cp.warpNum,
        s"InstrBufferService popFireMask width (${ibufSvc.popFireMask.getWidth}) != warpNum (${cp.warpNum})"
      )
      val credits = Vec.fill(cp.warpNum) {
        Reg(UInt(log2Up(ibufSvc.depth + 1) bits)) init ibufSvc.depth
      }
      (ibufSvc, credits)
    }
    val hasCreditMask = ibufCreditOpt match {
      case Some((_, credits)) => credits.map(_ > 0).asBits
      case None               => B(cp.warpNum bits, default -> true)
    }

    val readyWarps = activeWarps & ~stalledWarps & hasCreditMask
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

    ibufCreditOpt.foreach { case (ibufSvc, ibufCredits) =>
      val depth = ibufSvc.depth
      when(baseDcrsIf.fire) {
        for (w <- 0 until cp.warpNum) {
          assert(
            ibufCredits(w) === depth,
            s"InstrBuffer credit leak before kernel launch on warp $w"
          )
        }
      }
      for (w <- 0 until cp.warpNum) {
        val dec = selStream.fire && (selWid === w)
        val inc = ibufSvc.popFire(w)
        when(dec) {
          assert(ibufCredits(w) > 0, s"InstrBuffer credit underflow on warp $w")
        }
        when(inc) {
          assert(ibufCredits(w) < depth, s"InstrBuffer credit overflow on warp $w")
        }
        ibufCredits(w) := ibufCredits(w) + inc.asUInt - dec.asUInt
      }
    }

    selNode.driveFrom(selStream){ case (node, nodata) =>
      node(pc) := warpPCs(selWid)
      node(warpId) := selWid
      node(threadMask) := activeThreads(selWid)
      node(uuid) := uuidCtr
    }

    GenerationFlags.simulation {
      val simResumeCheck = new Area {
        val instrId = Payload(UInt(16 bits))
        val instrIdCtr = Counter(1 << 16, inc = selStream.fire)
        val stalledId = Reg(Vec(UInt(16 bits), cp.warpNum))

        when(selStream.fire) {
          stalledId(selWid) := instrIdCtr.value
        }
        selNode(instrId) := instrIdCtr.value

        for (resumeWarpNode <- resumeWarpNodeArray) {
          when(resumeWarpNode.isFiring) {
            val rwWid = resumeWarpNode(cp.warpId)
            assert(
              stalledWarps(rwWid) === True,
              "resumeWarp fired on non-stalled warp"
            )
            assert(
              resumeWarpNode(instrId) === stalledId(rwWid),
              "resumeWarp instrId mismatch (duplicate or stale resume)"
            )
          }
        }

        for (Seq(a, b) <- resumeWarpNodeArray.toSeq.combinations(2)) {
          assert(
            !(a.isFiring && b.isFiring && a(cp.warpId) === b(cp.warpId)),
            "multiple resumeWarpNodes fired for same warp in same cycle"
          )
        }
      }.setName("simResumeCheck")
    }
  }
}
