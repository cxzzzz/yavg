package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusConfig}
import yavg.rtl.lib.pipeline.PipelineService

import scala.collection.immutable.Seq

case class InstrMemFlags() extends Bundle {}

case class InstrMemTag(warpNum: Int) extends Bundle {
  val wid = UInt(log2Up(warpNum) bits)
}

class FetchPlugin(cp: YavgCoreParam)
    extends FiberPlugin
    with FetchService
    with PipelineService {

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  lazy val memIf = host.rework {
    master(
      CoreMemBus(
        CoreMemBusConfig(
          dataWidth = cp.instrWidth,
          addrWidth = cp.iCacheAddWidth,
          flagsGen = InstrMemFlags(),
          tagGen = InstrMemTag(cp.warpNum)
        )
      )
    )
  }

  val logic = during build new Area {

    import cp._

    val inNode, reqNode, reorderInNode, reorderOutNode, rspNode, joinNode,
        outNode = Node()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(warpNum) bits)

    inNode >> ForkL(synchronous = false) >> Seq(reqNode, reorderInNode)
    reorderInNode >> ReorderL(warpNum)(
      reorderInAddr,
      reorderOutAddr
    ) >> reorderOutNode
    Seq(reorderOutNode, rspNode) >> JoinL() >> joinNode >-> outNode

    val req = new reqNode.Area {
      this.driveTo(memIf.req) { (r, _) =>
        r.write := False
        r.mask.setAll()
        r.data := 0
        r.address := pc
        r.tag.wid := warpId
      }
      when(memIf.req.fire) {
        assert(
          pc % (instrWidth / 8) === 0,
          s"PC must be aligned to ${instrWidth / 8} bytes"
        )
      }
    }

    reorderInAddr := reorderInNode(warpId)

    reorderOutAddr := memIf.rsp.tag.wid
    rspNode.driveFrom(memIf.rsp) { (node, rsp) =>
      node(instr) := rsp.data
    }
  }
}
