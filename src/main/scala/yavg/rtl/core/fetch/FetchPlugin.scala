package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, CtrlLink, ForkLink, JoinLink, Link, Node, Payload, StageLink}
import yavg.lib.plugin._
import yavg.YavgCoreParam
import yavg.rtl.lib.pipeline.{CtrlNode, ReorderLink}
import yavg.rtl.lib.FiberPlugin
import spinal.core.HardMap
import yavg.rtl.misc.{PipelineComponent, PipelineService}
import yavg.rtl.lib.mem.{CoreMemBus, CoreMemBusConfig}

import scala.collection.immutable.Seq

case class FetchMemFlags() extends Bundle {
}
case class FetchMemTag(warpNum:Int) extends Bundle {
  val wid = UInt(log2Up(warpNum) bits)
}

class FetchPlugin(cp:YavgCoreParam) extends FiberPlugin with FetchService with PipelineService {


  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq(logic.outNode)

  override def getICacheIf: CoreMemBus[FetchMemFlags, FetchMemTag] = logic.iCacheIf

  val logic = during build new Area{


    import cp._

    val iCacheIf = master(CoreMemBus(CoreMemBusConfig(
      dataWidth = cp.instrWidth,
      addrWidth = cp.iCacheAddWidth,
      flagsGen = FetchMemFlags(),
      tagGen = FetchMemTag(warpNum)
    )))

    val inNode, reorderInNode, reorderOutNode, outNode = CtrlNode()
    val reorderInAddr, reorderOutAddr = UInt(log2Up(warpNum) bits)
    inNode >> reorderInNode >>ReorderL(warpNum)(reorderInAddr, reorderOutAddr)>> reorderOutNode >-> outNode

    val in = new inNode.Area{
      translateIntoStream(iCacheIf.req){
        r => {
          r.write := True
          //r.flags
          r.mask.setAll()
          r.data := 0
          r.address := pc
          r.tag.wid := warpId
        }
      }
      when(iCacheIf.req.fire){
        assert(pc % 4 === 0, "PC must be aligned to 4 bytes")
      }
    }

    val reorderIn = new reorderInNode.Area{
      reorderInAddr := warpId
    }


    val reorderOut = new outNode.Area{
      translateFromStream(iCacheIf.rsp){rsp =>
        instr := rsp.data
        reorderOutAddr := rsp.tag.wid
      }
    }
  }
}
