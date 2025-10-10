package yavg.sim

import yavg.GlobalParam
import yavg.isa.{Instruction, InstructionModel, Vortex, VortexSimContext}
import yavg.sim.WarpSimulator.lock

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Await, Future}
import scala.util.control.Breaks.{break, breakable}
import scribe._

import scribe._

object WarpSimulator {
  val lock =  new AnyRef
}

class WarpSimulator[SCTX <: BasicSimContext](val warpId:Int, val ctx: SCTX) {

  def tick(): Unit = {
    val pc = ctx.schedule.warpPCs(warpId).get
    val instr = ctx.iCache.getInstr(pc).asInstanceOf[InstructionModel[SCTX]]

    scribe.debug(s"warp $warpId @0x${pc.toHexString}: ${instr}")

    //println(s"warp $warpId @0x${pc.toHexString}: ${instr}")
    instr.sim(warpId)(ctx)
    ctx.schedule.tick()
  }

  def run:Future[Unit] = Future{
    breakable {
      while (true) {
        lock.synchronized {
          val warpActives = ctx.schedule.activeWarps.map(_.get)
          val warpActive = warpActives(warpId)
          if (warpActive) {
            tick()
          } else {
            val active = warpActives.reduce(_ | _)
            if (!active) break()
          }
        }
      }
    }
  }
}

class CoreSimulator[SCTX <: BasicSimContext](val gp:GlobalParam, val ctx: SCTX, val warpSimulatorGen: (Int, SCTX) => WarpSimulator[SCTX]) {
  val warps = for(warpId <- 0 until gp.warpNum) yield {
    warpSimulatorGen(warpId, ctx)
  }

  var startupPC:Long = 0

  def setStartupPC(pc:Long):this.type = {
    startupPC = pc
    this
  }

  def reset():Unit = {
    ctx.reset()
  }

  def run() = {
    ctx.schedule.warpPCs.foreach(_.update(startupPC))
    Await.result(Future.sequence(warps.map(_.run)), scala.concurrent.duration.Duration.Inf)
  }
}
