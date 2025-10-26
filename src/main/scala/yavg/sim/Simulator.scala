package yavg.sim

import yavg.GlobalParam
import yavg.isa.{Instruction, InstructionModel, Vortex}
import yavg.ctx.{Context, ICachePlugin}

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.control.Breaks.{break, breakable}
import scribe._
import yavg.ctx.core.SchedulePlugin

import java.util.concurrent.Executors

class WarpSimulator(val warpId:Int, val ctx: Context) {

  val sch = ctx.host[SchedulePlugin]
  val icache = ctx.host[ICachePlugin]

  def tick(): Unit = {
    val pc = sch.warpPCs(warpId).get
    val instr = icache.getInstr(pc).asInstanceOf[InstructionModel]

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
  val gp = ctx.host[GlobalParam]
  val warps = for(warpId <- 0 until gp.warpNum) yield {
    new WarpSimulator(warpId, ctx)
  }
  println(warps)

  def reset():Unit = {
    ctx.reset()
  }

  def run(pc:Long) = {
    val sch = ctx.host[SchedulePlugin]
    sch.warpPCs.foreach(_.update(pc))

    val threadPool = Executors.newFixedThreadPool(gp.warpNum)
    val ec = ExecutionContext.fromExecutor(threadPool)
    Await.result(Future.sequence(warps.map(warp=>Future{warp.run()}(ec))), scala.concurrent.duration.Duration.Inf)
    threadPool.shutdown()
  }
}
