package yavg.tester.simulator

import yavg.GlobalParam
import yavg.isa.{Instruction, InstructionModel, Riscv32, Riscv32SimContext, Riscv32SimContextImpl}

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Await, Future}
import scala.util.control.Breaks.{break, breakable}

class WarpSimulator[SCTX <: BasicSimContext](val warpId:Int, val ctx: SCTX) {

  def tick(): Unit = {
    val pc = ctx.schedule.warpPCs(warpId).get
    val instr = ctx.iCache.getInstr(pc).asInstanceOf[InstructionModel[SCTX]]
    instr.sim(warpId)(ctx)
    ctx.schedule.tick()
  }

  def run:Future[Unit] = Future{
    breakable {
      while (true) {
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

class CoreSimulator[SCTX <: BasicSimContext](val gp:GlobalParam, val ctx: SCTX, val warpSimulatorGen: (Int, SCTX) => WarpSimulator[SCTX]) {
  val warps = for(warpId <- 0 until gp.warpNum) yield {
    warpSimulatorGen(warpId, ctx)
  }

  def addInstrs(instrs:Seq[Instruction with InstructionModel[SCTX]], startAddr:Long): this.type = {
    ctx.iCache.addInstrs(instrs, startAddr)
    this
  }

  def setStartupPC(pc:Long):this.type = {
    for (warpId <- 0 until gp.warpNum) {
      ctx.schedule.warpPCs(warpId).update(pc)
    }
    this
  }

  def setWarpActive(warpId:Int, active:Boolean):this.type = {
    ctx.schedule.activeWarps(warpId).update(active)
    this
  }
  def setThreadMask(threadId:Int, threadMask:Boolean):this.type = {
    ctx.schedule.activeThreads(threadId/gp.warpNum)(threadId%gp.warpNum).update(threadMask)
    this
  }

  def run() = {
    Await.result(Future.sequence(warps.map(_.run)), scala.concurrent.duration.Duration.Inf)
  }
}


object Simulator extends App{
  import Riscv32._
  val gp = new GlobalParam(warpNum = 1, gpRegisterNum = 32, xlen = 32)
  val ctx = new Riscv32SimContextImpl(gp)
  val coreSimulator = new CoreSimulator[Riscv32SimContext](gp, ctx, (warpId, context) => new WarpSimulator[Riscv32SimContext](warpId, context))
  val instrs = ADD().RS1(0).RS2(0).RD(1) +:
      SUB().RS1(10).RS2(10).RD(5) +:
      TMC().RS1(5)  +: Nil
  coreSimulator.setStartupPC(0).setWarpActive(0, true).setThreadMask(0, true).addInstrs(instrs, 0)
  coreSimulator.run()
  println(ctx.regfile.read(0)(0)(1))
}
