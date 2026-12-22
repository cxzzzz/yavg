package yavg.rtl.soc

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.com.uart.{
  BmbUartCtrl,
  Uart,
  UartCtrlGenerics,
  UartCtrlInitConfig,
  UartCtrlMemoryMappedConfig,
  UartParityType
}
import yavg.emu.ctx.mem.{MmioModel, UartModel}
import yavg.rtl.lib.plugin.FiberPlugin

trait UartService {
  def cfg: UartCtrlMemoryMappedConfig
  def uartIo: Uart
  def mapping: SizeMapping
}

class UartPlugin(
    val cfg: UartCtrlMemoryMappedConfig = UartCtrlMemoryMappedConfig(
      uartCtrlConfig = new UartCtrlGenerics(),
      initConfig = UartCtrlInitConfig(
        baudrate = 115200,
        dataLength = 7,
        parity = UartParityType.EVEN
      )
    )
) extends FiberPlugin
    with UartService
    with SocPlatformContributor
    with MmioModelProvider {

  override def isolateComponent: Boolean = false
  override protected def defaultHeaderPrefix: Option[String] = Some("UART")

  val pre = during setup new Area {
    val size = BigInt(1) << BmbUartCtrl.addressWidth
    val cap = BmbUartCtrl.getBmbCapabilities(
      BmbAccessCapabilities(addressWidth = BmbUartCtrl.addressWidth, dataWidth = 32)
    )
    val port = host[SocBusService].addMmioSlave(size = size, capabilities = cap)
  }

  lazy val uartIo: Uart = host.rework {
    master(
      Uart(
        ctsGen = cfg.uartCtrlConfig.ctsGen,
        rtsGen = cfg.uartCtrlConfig.rtsGen
      )
    ).setWeakName("io_uart")
  }

  val logic = during build new Area {
    val ctrl = BmbUartCtrl(config = cfg, bmbParameter = pre.port.bmbParam)
    pre.port.connect(ctrl.io.bus)
    ctrl.io.uart <> uartIo
  }

  override def mapping: SizeMapping = pre.port.mapping.get
  override def mmioModel: MmioModel = new UartModel(mapping)

  override protected def localHeaderDefines: Seq[(String, BigInt)] = Seq(
    "BASE_ADDR" -> mapping.base
  )
}
