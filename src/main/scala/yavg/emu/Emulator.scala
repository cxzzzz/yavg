package yavg.emu

import yavg.YavgCoreParam
import yavg.isa.{Instruction, InstructionModel, Yavg}
import yavg.ctx.Context

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Await, ExecutionContext, Future, TimeoutException}
import scala.concurrent.duration._
import scala.util.control.Breaks.{break, breakable}
import scribe._
import yavg.ctx.core.SchedulePlugin
import yavg.ctx.mem.MemPlugin

import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicLong

private[emu] class WarpEmulator(val warpId:Int, val ctx: Context, tickCounter: AtomicLong) {
  val sch = ctx.host[SchedulePlugin]
  val mem = ctx.host[MemPlugin]

  def tick(): Unit = {
    tickCounter.incrementAndGet()
    val pc = sch.warpPCs(warpId).get
    val instr = mem.readInstr(pc).asInstanceOf[InstructionModel]

    scribe.debug(s"warp $warpId @0x${pc.toHexString}: ${instr}")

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

class CoreEmulator(val ctx: Context) {
  val cp = ctx.host[YavgCoreParam]

  private val tickCounter = new AtomicLong(0)

  val warps = for (warpId <- 0 until cp.warpNum) yield {
    new WarpEmulator(warpId, ctx, tickCounter)
  }
  println(warps)

  def reset(): Unit = {
    tickCounter.set(0)
    ctx.reset()
  }

  /** Run the emulator
   *  @param pc Startup PC
   *  @param emuTimeout Emulator timeout in seconds, default 300 seconds (5 minutes)
   */
  def run(pc: Long, emuTimeout: Int = 300): Unit = {
    val timeout: FiniteDuration = emuTimeout.seconds
    val sch = ctx.host[SchedulePlugin]
    sch.setStartupPC(pc)

    val threadPool = Executors.newFixedThreadPool(cp.warpNum)
    val ec = ExecutionContext.fromExecutor(threadPool)

    try {
      Await.result(Future.sequence(warps.map(warp => Future {
        warp.run()
      }(ec))), timeout)
    } catch {
      case _: TimeoutException =>
        throw new RuntimeException(s"Emulator timeout after ${emuTimeout}s")
    } finally {
      threadPool.shutdown()
    }
  }
}

class TopEmulator(ctx: Context) extends CoreEmulator(ctx)

