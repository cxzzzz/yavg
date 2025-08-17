package yavg.isa

import yavg.tester.simulator.{BasicSimContext, SimContext}

trait InstructionModel[-SCTX <: SimContext] {
  def sim(warpId:Int)(implicit ctx: SCTX): Unit
}

trait WarpIndependentInstructionModel[-SCTX <: BasicSimContext] extends InstructionModel[SCTX] {
  def warpSim(warpId:Int)(implicit ctx: SCTX): Unit
  override def sim(warpId:Int)(implicit ctx: SCTX): Unit = warpSim(warpId)(ctx)
}

trait ThreadIndependentInstructionModel[-SCTX <: BasicSimContext] extends InstructionModel[SCTX] with WarpIndependentInstructionModel[SCTX] {
  def threadSim(warpId:Int, threadId:Int)(implicit ctx: SCTX): Unit
  override def warpSim(warpId:Int)(implicit ctx: SCTX): Unit = {
    val warpActive = ctx.schedule.activeWarps(warpId)
    val threadMasks = ctx.schedule.activeThreads(warpId)
    val threadNum = threadMasks.length
    for (threadId <- 0 until threadNum) {
      if(threadMasks(threadId).get) threadSim(warpId, threadId)(ctx)
    }
  }
}

