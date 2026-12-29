package yavg.rtl.soc

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import yavg.rtl.core.schedule.BaseDcrs
import yavg.rtl.lib.plugin.FiberPlugin

trait SocCtrlService {
  private var nextRegOffset = 0
  private def allocReg(words: Int = 1): Int = {
    val off = nextRegOffset
    nextRegOffset += words * 4
    off
  }

  val ctrlOffset: Int = allocReg()
  val statusOffset: Int = allocReg()
  val startPcOffset: Int = allocReg()
  val startArgOffset: Int = allocReg()
  val kernelCyclesLoOffset: Int = allocReg()
  val kernelCyclesHiOffset: Int = allocReg()

  def regSpaceBytes: Int = nextRegOffset

  def baseAddr: BigInt
  def baseDcrs: Stream[BaseDcrs]
}

class SocCtrlPlugin(xlen: Int = 32)
    extends FiberPlugin with SocCtrlService with SocPlatformContributor {

  require(xlen == 32, s"SocCtrlPlugin only supports 32-bit xlen, got $xlen")

  override protected def defaultHeaderPrefix: Option[String] = Some("SOC_CTRL")

  val pre = during setup new Area {
    val addressWidth = log2Up(regSpaceBytes)
    val cap = BmbSlaveFactory.getBmbCapabilities(
      accessSource = BmbAccessCapabilities(
        addressWidth = addressWidth,
        dataWidth = 32
      ),
      addressWidth = addressWidth,
      dataWidth = 32
    )
    val port = host[SocBusService].addMmioSlave(
      size = BigInt(1) << addressWidth,
      capabilities = cap
    )
  }

  override lazy val baseDcrs: Stream[BaseDcrs] = targetComponent.rework {
    Stream(BaseDcrs(xlen))
  }

  val logic = during build new Area {
    val bus = Bmb(pre.port.bmbParam)
    pre.port.connect(bus)

    val busCtrl = BmbSlaveFactory(bus)

    baseDcrs.valid.setAsReg() init False
    when(baseDcrs.fire) {
      baseDcrs.valid := False
    }
    busCtrl.setOnSet(baseDcrs.valid, address = ctrlOffset, bitOffset = 0)
    busCtrl.read(baseDcrs.valid, address = ctrlOffset, bitOffset = 0)

    busCtrl.read(!baseDcrs.ready, address = statusOffset, bitOffset = 0)
    busCtrl.read(baseDcrs.valid, address = statusOffset, bitOffset = 1)

    baseDcrs.payload.startupPC.setAsReg() init 0
    baseDcrs.payload.startupArg.setAsReg() init 0
    busCtrl.readAndWriteMultiWord(baseDcrs.payload.startupPC, address = startPcOffset)
    busCtrl.readAndWriteMultiWord(baseDcrs.payload.startupArg, address = startArgOffset)

    val kernelCycles = Reg(UInt(64 bits)) init 0
    when(baseDcrs.fire) {
      kernelCycles := 0
    } elsewhen (!baseDcrs.ready) {
      kernelCycles := kernelCycles + 1
    }
    busCtrl.read(kernelCycles(31 downto 0), address = kernelCyclesLoOffset)
    busCtrl.read(kernelCycles(63 downto 32), address = kernelCyclesHiOffset)
  }

  override def baseAddr: BigInt = pre.port.mapping.get.base

  override protected def localHeaderDefines: Seq[(String, BigInt)] = Seq(
    "BASE_ADDR" -> baseAddr,
    "CTRL_OFFSET" -> ctrlOffset,
    "STATUS_OFFSET" -> statusOffset,
    "START_PC_OFFSET" -> startPcOffset,
    "START_ARG_OFFSET" -> startArgOffset,
    "KERNEL_CYCLES_LO_OFFSET" -> kernelCyclesLoOffset,
    "KERNEL_CYCLES_HI_OFFSET" -> kernelCyclesHiOffset
  )
}
