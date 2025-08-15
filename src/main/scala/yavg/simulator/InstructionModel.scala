package yavg.simulator

import yavg.GlobalParam
import yavg.isa.Instruction

import scala.collection.mutable

trait InstructionModel[-SCTX <: SimContext] {
  def sim(warpId:Int)(implicit ctx: SCTX): Unit
}

trait WarpIndependentInstructionModel[-SCTX <: SimContext] extends InstructionModel[SCTX] {
  def warpSim(warpId:Int)(implicit ctx: SCTX): Unit
  override def sim(warpId:Int)(implicit ctx: SCTX): Unit = warpSim(warpId)(ctx)
}


trait ThreadIndependentInstructionModel[-SCTX <: SimContext] extends InstructionModel[SCTX] with WarpIndependentInstructionModel[SCTX] {
  def threadSim(threadId:Int)(implicit ctx: SCTX): Unit
  override def warpSim(warpId:Int)(implicit ctx: SCTX): Unit = {
    import ctx.gp
    val warpActive = ctx.warpActives(warpId)
    val threadMask = ctx.threadMasks(warpId)
    for (thread <- 0 until gp.threadNumPerWarp) {
      val threadId = warpId * gp.threadNumPerWarp + thread
      if(threadMask(thread).get) threadSim(threadId)(ctx)
    }
  }
}

