package yavg.rtl.soc

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import yavg.rtl.core.schedule.BaseDcrs
import yavg.rtl.lib.plugin.FiberPlugin

trait SocCtrlService {
  val statusOffset: Int = 0
  val startPcOffset: Int = 4
  val startArgOffset: Int = 8

  def baseAddr: BigInt
  def baseDcrs: Stream[BaseDcrs]
}

class SocCtrlPlugin(xlen: Int = 32)
    extends FiberPlugin with SocCtrlService with SocPlatformContributor {

  require(xlen == 32, s"SocCtrlPlugin only supports 32-bit xlen, got $xlen")

  override protected def defaultHeaderPrefix: Option[String] = Some("SOC_CTRL")

  val pre = during setup new Area {
    val addressWidth = 4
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
    busCtrl.write(baseDcrs.valid, address = statusOffset)
    when(baseDcrs.fire) {
      baseDcrs.valid := False
    }
    busCtrl.read(baseDcrs.ready, address = statusOffset)

    baseDcrs.payload.startupPC.setAsReg() init 0
    baseDcrs.payload.startupArg.setAsReg() init 0
    busCtrl.readAndWriteMultiWord(baseDcrs.payload.startupPC, address = startPcOffset)
    busCtrl.readAndWriteMultiWord(baseDcrs.payload.startupArg, address = startArgOffset)
  }

  override def baseAddr: BigInt = pre.port.mapping.get.base

  override protected def localHeaderDefines: Seq[(String, BigInt)] = Seq(
    "BASE_ADDR" -> baseAddr,
    "STATUS_OFFSET" -> statusOffset,
    "START_PC_OFFSET" -> startPcOffset,
    "START_ARG_OFFSET" -> startArgOffset
  )
}
