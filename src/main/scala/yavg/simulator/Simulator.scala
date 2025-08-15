package yavg.simulator

import yavg.GlobalParam
import yavg.isa.{Riscv32, Riscv32SimContext}

import scala.concurrent.{Await, Future}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.control.Breaks.{break, breakable}

class WarpSimulator[SCTX <: SimContext](val warpId:Int, val context: SCTX) {
  private var isPCUpdated = false

  def tick(): Unit = {
    val pc = context.warpPCs(warpId).get
    val instr = context.instrs(pc)
    instr.sim(warpId)(context)
    context.tick()
  }

  def run:Future[Unit] = Future{
    breakable {
      while (true) {
        val warpActives = context.warpActives.map(_.get)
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

class CoreSimulator[SCTX <: SimContext](val gp:GlobalParam, val context: SCTX, val warpSimulatorGen: (Int, SCTX) => WarpSimulator[SCTX]) {
  val warps = for(warpId <- 0 until gp.warpNum) yield {
    warpSimulatorGen(warpId, context)
  }

  def setInstrs(instrs:Seq[InstructionModel[SCTX]], startPC:Long): this.type = {
    for ((instr,idx) <- instrs.zipWithIndex) {
      val addr = startPC + idx*context.gp.xlen/8
      context.instrs(addr) = instr
    }
    this
  }

  def setPC(pc:Long):this.type = {
    for (warpId <- 0 until gp.warpNum) {
      context.warpPCs(warpId).update(pc)
    }
    this
  }

  def setWarpActive(warpId:Int, active:Boolean):this.type = {
    context.warpActives(warpId).update(active)
    this
  }
  def setThreadMask(threadId:Int, threadMask:Boolean):this.type = {
    context.threadMasks(threadId/gp.warpNum)(threadId%gp.warpNum).update(threadMask)
    this
  }

  def run() = {
    Await.result(Future.sequence(warps.map(_.run)), scala.concurrent.duration.Duration.Inf)
  }
}

object Simulator extends App{
  import Riscv32._
  val gp = new GlobalParam(warpNum = 1, gpRegisterNum = 32, xlen = 32)
  val context = new Riscv32SimContext(gp)
  val coreSimulator = new CoreSimulator[Riscv32SimContext](gp, context, (warpId, context) => new WarpSimulator[Riscv32SimContext](warpId, context))
  val instrs = ADD().RS1(0).RS2(0).RD(1) +:
      SUB().RS1(10).RS2(10).RD(5) +:
      TMC().RS1(5)  +: Nil
  coreSimulator.setPC(0).setWarpActive(0, true).setThreadMask(0, true).setInstrs(instrs, 0)
  coreSimulator.run()
  println(context.regfiles(0)(0).read(1))
}
