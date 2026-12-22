package yavg.test.runner

import scala.collection.concurrent.TrieMap

import spinal.core.sim._
import yavg.YavgSocketParam
import yavg.emu.CoreEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.isa.YavgCoreContext
import yavg.rtl.core.YavgCore
import yavg.rtl.soc.{SocPlatformConfig, YavgSoc}
import yavg.rtl.socket.YavgSocket
import yavg.test.cases.Program

/** Simulation target for YavgSocket with software-backed BMB responders on mem and mmio. */
class SocketTarget(refSocOpt: Option[YavgSoc] = None) extends SimTarget[YavgSocket] {
  private val refSocCache = TrieMap[YavgSocketParam, YavgSoc]()
  private def refSocOf(dut: YavgSocket): YavgSoc =
    refSocOpt.getOrElse(
      refSocCache.getOrElseUpdate(dut.sp, YavgSoc.inspect(YavgSoc.default(sp = dut.sp)))
    )

  override def coresOf(dut: YavgSocket): Seq[YavgCore] = dut.cores
  override def clockPeriod: Long = 10L
  override def platformConfigOf(dut: YavgSocket): SocPlatformConfig =
    refSocOf(dut).platformConfig
  override def createEmulator(dut: YavgSocket): CoreEmulator = {
    val cores = coresOf(dut)
    require(cores.size == 1, s"CoreEmulator expects 1 core, got ${cores.size}")
    new CoreEmulator(new YavgCoreContext(cores.head.cp, refSocOf(dut).mmioModels))
  }

  override def open(dut: YavgSocket): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val mem = new MemPlugin(refSocOf(dut).mmioModels)

    override def reset(): Unit = {
      dut.io.baseDcrs.valid #= false
      cd.forkStimulus(clockPeriod)
    }

    override def load(program: Program): Unit = {
      RawMemLoader.load(mem, program)
      BmbSimResponder.attach(dut.io.mem, cd, mem)
      BmbSimResponder.attach(dut.io.mmio, cd, mem)
    }

    override def start(startupPC: Long): Unit = {
      cd.waitSampling(10)
      dut.io.baseDcrs.valid #= true
      dut.io.baseDcrs.startupPC #= startupPC
      cd.waitSamplingWhere(dut.io.baseDcrs.ready.toBoolean)
      dut.io.baseDcrs.valid #= false
    }
  }
}

object SocketTarget extends SocketTarget(None) {
  def apply(refSoc: YavgSoc): SocketTarget = new SocketTarget(Some(refSoc))
}
