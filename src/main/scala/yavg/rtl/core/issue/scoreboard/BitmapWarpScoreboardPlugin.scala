package yavg.rtl.core.issue.scoreboard

import spinal.core._
import spinal.lib.Flow
import spinal.lib.misc.pipeline._
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.WriteBackCommit
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin

import scala.collection.mutable

class BitmapWarpScoreboardPlugin(registerNum: Int)
    extends FiberPlugin
    with WarpScoreboardService
    with PipelineService {

  val srcs = mutable.LinkedHashSet[RegSrcOperand]()
  val dsts = mutable.LinkedHashSet[RegDstOperand]()

  val wbCommitGens = mutable.ArrayBuffer[() => Flow[WriteBackCommit]]()

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  override def addDstOperand(dst: RegDstOperand): Unit = {
    assert(dst.addrWidth == log2Up(registerNum))
    dsts.add(dst)
  }

  override def addWriteBackCommit(commit: => Flow[WriteBackCommit]): Unit = {
    wbCommitGens.append(() => commit)
  }

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  val logic = during build new Area {
    val inNode, outNode = Node()
    val checkHazardCtrl = CtrlLink()
    // Isolate InstrBuffer popPtr fanout (entry) and 8-way ArbiterL ready (exit) from inUse CE.
    inNode >-> checkHazardCtrl >> DecoupleL() >> outNode

    val inUse = Reg(Bits(registerNum bits)) init 0
    val checkHazard = new checkHazardCtrl.Area {
      val raw = srcs
        .map(src => src.valid && inUse(src.addr))
        .foldLeft(False)(_ || _)
      val waw = dsts
        .map(dst => dst.valid && inUse(dst.addr))
        .foldLeft(False)(_ || _)
      haltWhen(raw || waw)

      when(down.isFiring) {
        for (dst <- dsts) {
          when(dst.valid && dst.addr =/= 0) {
            inUse(dst.addr) := True
          }
        }
      }
    }

    for (wbCommitGen <- wbCommitGens) {
      val wbCommit = wbCommitGen()
      assert(wbCommit.addr.getWidth == log2Up(registerNum))
      when(wbCommit.valid) {
        inUse(wbCommit.addr) := False
      }
    }
  }
}
