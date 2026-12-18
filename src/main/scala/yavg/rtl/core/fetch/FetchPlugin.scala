package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbSourceParameter}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.rtl.lib.pipeline.PipelineService

import scala.collection.immutable.Seq

class FetchPlugin(cp: YavgCoreParam)
    extends FiberPlugin
    with FetchService
    with PipelineService {

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  private val fetchBmbParam = BmbAccessParameter(cp.iCacheAddWidth, cp.instrWidth)
    .addSources(
      cp.warpNum,
      BmbSourceParameter(contextWidth = 0, lengthWidth = log2Up(cp.instrByte), canWrite = false, canMask = false)
    )
    .toBmbParameter()

  lazy val memIf = host.rework {
    master(Bmb(fetchBmbParam))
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
      this.driveTo(memIf.cmd) { (cmd, _) =>
        cmd.setRead()
        cmd.address := pc
        cmd.length := cp.instrByte - 1
        cmd.source := warpId
        cmd.last := True
      }
      when(memIf.cmd.fire) {
        assert(
          pc % cp.instrByte === 0,
          s"PC must be aligned to ${cp.instrByte} bytes"
        )
      }
    }

    reorderInAddr := reorderInNode(warpId)

    reorderOutAddr := memIf.rsp.source
    rspNode.driveFrom(memIf.rsp) { (node, rsp) =>
      node(instr) := rsp.data
    }
  }
}
