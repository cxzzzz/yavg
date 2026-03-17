package yavg.isa

import yavg.emu.ctx.Context
import yavg.emu.ctx.core.SchedulePlugin

trait InstructionModel{
  def sim(warpId:Int)(implicit ctx: Context): Unit
}

trait WarpIndependentInstructionModel extends InstructionModel {
  def warpSim(warpId:Int)(implicit ctx: Context): Unit
  override def sim(warpId:Int)(implicit ctx: Context): Unit = warpSim(warpId)(ctx)
}

trait ThreadIndependentInstructionModel extends InstructionModel with WarpIndependentInstructionModel {
  def threadSim(warpId:Int, threadId:Int)(implicit ctx: Context): Unit
  override def warpSim(warpId:Int)(implicit ctx: Context): Unit = {
    val sch = ctx.host[SchedulePlugin]
    val warpActive = sch.activeWarps(warpId)
    assert(warpActive.get)
    val threadMasks = sch.activeThreads(warpId)
    val threadNum = threadMasks.length
    for (threadId <- 0 until threadNum) {
      if(threadMasks(threadId).get) threadSim(warpId, threadId)(ctx)
    }
  }
}

