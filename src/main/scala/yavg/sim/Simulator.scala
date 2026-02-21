package yavg.sim

import yavg.YavgCoreParam
import yavg.isa.{Instruction, InstructionModel, Yavg}
import yavg.ctx.Context

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.control.Breaks.{break, breakable}
import scribe._
import yavg.ctx.core.SchedulePlugin
import yavg.ctx.mem.MemPlugin

import java.util.concurrent.Executors

private[sim] class WarpSimulator(val warpId:Int, val ctx: Context) {
  val sch = ctx.host[SchedulePlugin]
  val mem = ctx.host[MemPlugin]

  def tick(): Unit = {
    val pc = sch.warpPCs(warpId).get
    val instr = mem.readInstr(pc).asInstanceOf[InstructionModel]

    scribe.debug(s"warp $warpId @0x${pc.toHexString}: ${instr}")

    //println(s"warp $warpId @0x${pc.toHexString}: ${instr}")
    instr.sim(warpId)(ctx)
    sch.tick(warpId)
  }

  def run() = {
    breakable {
      while (true) {
        sch.enter()
        val warpActives = sch.activeWarps.map(_.get)
        if(warpActives(warpId)) tick()
        sch.exit()
        if(!warpActives.exists(_ == true)) break()
      }
    }
  }
}

class CoreSimulator(val ctx: Context) {
  val cp = ctx.host[YavgCoreParam]
  val warps = for (warpId <- 0 until cp.warpNum) yield {
    new WarpSimulator(warpId, ctx)
  }
  println(warps)

  def reset(): Unit = {
    ctx.reset()
  }

  def run(pc: Long) = {
    val sch = ctx.host[SchedulePlugin]
    sch.setStartupPC(pc)

    val threadPool = Executors.newFixedThreadPool(cp.warpNum)
    val ec = ExecutionContext.fromExecutor(threadPool)
    Await.result(Future.sequence(warps.map(warp => Future {
      warp.run()
    }(ec))), scala.concurrent.duration.Duration.Inf)
    threadPool.shutdown()
  }
}