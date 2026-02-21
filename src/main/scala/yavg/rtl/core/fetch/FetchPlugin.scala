package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, CtrlLink, ForkLink, JoinLink, Link, Node, Payload, StageLink}
import yavg.lib.plugin._
import yavg.YavgCoreParam
import yavg.rtl.lib.pipeline.{CtrlNode, ReorderLink}
import yavg.rtl.lib.FiberPlugin
import spinal.core.HardMap
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusConfig}
import yavg.rtl.misc.{PipelineComponent, PipelineService}

import scala.collection.immutable.Seq

case class InstrMemFlags() extends Bundle {
}

case class InstrMemTag(warpNum:Int) extends Bundle {
  val wid = UInt(log2Up(warpNum) bits)
}

class FetchPlugin(cp:YavgCoreParam) extends FiberPlugin with FetchService with PipelineService {


  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq(logic.outNode)

  lazy val memIf = master(CoreMemBus(CoreMemBusConfig(
    dataWidth = cp.instrWidth,
    addrWidth = cp.iCacheAddWidth,
    flagsGen = InstrMemFlags(),
    tagGen = InstrMemTag(cp.warpNum)
  )))

  val logic = during build new Area{

    import cp._

    val inNode, reorderInNode, reorderOutNode, outNode = CtrlNode()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(warpNum) bits)
    inNode >> reorderInNode >>ReorderL(warpNum)(reorderInAddr, reorderOutAddr)>> reorderOutNode >-> outNode

    val in = new inNode.Area{
      translateIntoStream(memIf.req){
        r => {
          r.write := False
          //r.flags
          r.mask.setAll()
          r.data := 0
          r.address := pc
          r.tag.wid := warpId
        }
      }
      when(memIf.req.fire){
        assert(pc % (instrWidth / 8) === 0, s"PC must be aligned to ${instrWidth / 8} bytes")
      }
    }

    val reorderIn = new reorderInNode.Area{
      reorderInAddr := warpId
    }


    val reorderOut = new reorderOutNode.Area{
      translateFromStream(memIf.rsp){ rsp =>
        instr := rsp.data
        reorderOutAddr := rsp.tag.wid
      }
    }
  }
}
