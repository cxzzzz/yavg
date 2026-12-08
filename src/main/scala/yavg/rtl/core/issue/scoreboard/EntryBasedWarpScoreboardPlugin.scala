package yavg.rtl.core.issue.scoreboard

import spinal.core._
import spinal.lib.{Flow, OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.lib.FiberPlugin
import yavg.rtl.lib.pipeline.TypedNode
import yavg.rtl.misc.PipelineService

import scala.collection.mutable

class EntryBasedWarpScoreboardPlugin(
    cp: YavgCoreParam,
    entryNum: Int,
    threadGranulity: Boolean = true
) extends FiberPlugin
    with WarpScoreboardService
    with PipelineService {

  assert(threadGranulity, "only thread granulity is supported now")

  val srcs = mutable.LinkedHashSet[RegSrcOperand]()
  val dsts = mutable.LinkedHashSet[RegDstOperand]()

  val wbNodes = mutable.ArrayBuffer[TypedNode[WriteBackPayload]]()

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == log2Up(cp.gpRegisterNum))
    srcs.add(src)
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    assert(dst.addrWidth == log2Up(cp.gpRegisterNum))
    dsts.add(dst)
  }

  override def addWriteBackNode(node: TypedNode[WriteBackPayload]): Unit = {
    assert(node.payloads.addrWidth == log2Up(cp.gpRegisterNum))
    wbNodes.append(node)
  }

  override def headNodes = Seq(logic.inNode)
  override def tailNodes = Seq(logic.outNode)

  case class WriteEntry() extends Bundle {
    val addr = UInt(log2Up(cp.gpRegisterNum) bits)
    val threadMask = Bits(cp.threadNumPerWarp bits)
  }

  // TODO: fix war
  val logic = during build new Area {

    val writeEntryTable = Vec.fill(entryNum) { Reg(WriteEntry()) }
    val writeEntryValids = Vec.fill(entryNum) { Reg(Bool()) init False }
    assert(dsts.size == 1, "only one dst operand is supported now")
    val emptyEntryIdx = OHToUInt(OHMasking.first(writeEntryValids))
    val writeEntryFull = writeEntryValids.reduce(_ && _)
    val dst = dsts.head

    val inNode, outNode = Node()
    val checkRawCtrl = CtrlLink()
    inNode >> checkRawCtrl >-> outNode

    val checkRaw = new checkRawCtrl.Area {

      val raw = (for (src <- srcs) yield {
        val srcRaw = src.valid && (for (entryIdx <- 0 until entryNum) yield {
          val entry = writeEntryTable(entryIdx)
          val entryValid = writeEntryValids(entryIdx)
          entryValid && entry.addr === src.addr && (entry.threadMask & cp.threadMask).orR
        }).reduce(_ || _)
        srcRaw
      }).reduce(_ || _)
      haltWhen(raw || writeEntryFull)

      when(down.isFiring) {
        when(dst.valid) {
          writeEntryValids(emptyEntryIdx) := True
          writeEntryTable(emptyEntryIdx).addr := dst.addr
          writeEntryTable(emptyEntryIdx).threadMask := cp.threadMask
        }
      }
    }

    for (entryIdx <- 0 until entryNum) {
      val entry = writeEntryTable(entryIdx)
      for (wbNode <- wbNodes) {
        when(wbNode.isFiring && writeEntryValids(entryIdx)) {
          import wbNode._
          when(
            wbNode.payloads.addr === entry.addr && (cp.threadMask & entry.threadMask).orR
          ) {
            assert(cp.threadMask === entry.threadMask, "thread mask mismatch")
            writeEntryValids(entryIdx) := False
          }
        }
      }
    }
  }
}
