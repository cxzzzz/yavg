package yavg.rtl.core.issue.scoreboard

import spinal.core._
import spinal.lib.{Flow, OHMasking, OHToUInt}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackCommit
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin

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

  val wbCommitGens = mutable.ArrayBuffer[() => Flow[WriteBackCommit]]()

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == log2Up(cp.gpRegisterNum))
    srcs.add(src)
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    assert(dst.addrWidth == log2Up(cp.gpRegisterNum))
    dsts.add(dst)
  }

  override def addWriteBackCommit(commit: => Flow[WriteBackCommit]): Unit = {
    wbCommitGens.append(() => commit)
  }

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  case class WriteEntry() extends Bundle {
    val addr = UInt(log2Up(cp.gpRegisterNum) bits)
    val threadMask = Bits(cp.threadNumPerWarp bits)
  }

  val logic = during build new Area {
    val writeEntryTable = Vec.fill(entryNum) { Reg(WriteEntry()) }
    val writeEntryValids = Vec.fill(entryNum) { Reg(Bool()) init False }
    assert(dsts.size == 1, "only one dst operand is supported now")
    val emptyEntryIdx = OHToUInt(OHMasking.first(~writeEntryValids.asBits))
    val writeEntryFull = writeEntryValids.reduce(_ && _)
    val dst = dsts.head

    val inNode, outNode = Node()
    val checkHazardCtrl = CtrlLink()
    inNode >> checkHazardCtrl >-> outNode

    val checkHazard = new checkHazardCtrl.Area {
      def entryConflict(addr: UInt): Bool = {
        (for (entryIdx <- 0 until entryNum) yield {
          val entry = writeEntryTable(entryIdx)
          val entryValid = writeEntryValids(entryIdx)
          entryValid && entry.addr === addr && (entry.threadMask & cp.threadMask).orR
        }).reduce(_ || _)
      }

      val dstWrite = dst.valid && dst.addr =/= 0
      val raw = srcs
        .map(src => src.valid && entryConflict(src.addr))
        .foldLeft(False)(_ || _)
      val waw = dstWrite && entryConflict(dst.addr)
      haltWhen(raw || waw || (dstWrite && writeEntryFull))

      when(down.isFiring && dstWrite) {
        writeEntryValids(emptyEntryIdx) := True
        writeEntryTable(emptyEntryIdx).addr := dst.addr
        writeEntryTable(emptyEntryIdx).threadMask := cp.threadMask
      }
    }

    val wbCommits = wbCommitGens.map(_())
    wbCommits.foreach { wbCommit =>
      assert(wbCommit.addr.getWidth == log2Up(cp.gpRegisterNum))
      assert(wbCommit.threadMask.getWidth == cp.threadNumPerWarp)
    }

    for (entryIdx <- 0 until entryNum) {
      val entry = writeEntryTable(entryIdx)
      for (wbCommit <- wbCommits) {
        when(wbCommit.valid && writeEntryValids(entryIdx)) {
          when(
            wbCommit.addr === entry.addr && (wbCommit.threadMask & entry.threadMask).orR
          ) {
            assert(wbCommit.threadMask === entry.threadMask, "thread mask mismatch")
            writeEntryValids(entryIdx) := False
          }
        }
      }
    }
  }
}
