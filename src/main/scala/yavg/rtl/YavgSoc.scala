package yavg.rtl

import spinal.core._
import spinal.core.fiber.Handle
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.com.uart.{BmbUartCtrl, Uart, UartCtrlMemoryMappedConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgTopParam}

class YavgSoc(
    val tp: YavgTopParam,
    coreGen: YavgCoreParam => YavgCore,
    loaderBmbParam: BmbParameter,
    uartCtrlMemoryMappedConfig: UartCtrlMemoryMappedConfig
) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam
  val memDataWidth = cp.xlen

  assert(
    (tp.uartMap.base & ((1L << BmbUartCtrl.addressWidth) - 1)) == 0,
    s"uartMap base (0x${tp.uartMap.base.toString(16)}) must be aligned to ${1 << BmbUartCtrl.addressWidth} bytes"
  )

  val io = new Bundle {
    val loaderBmb = slave(Bmb(loaderBmbParam))
    val baseDcrs = slave(Stream(new BaseDcrs(cp.xlen)))
    val uart = master(
      Uart(
        ctsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.ctsGen,
        rtsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.rtsGen
      )
    )
  }

  val socket = new YavgSocket(tp.socketParam, coreGen)
  socket.io.baseDcrs << io.baseDcrs

  private val ic = BmbInterconnectGenerator()
  ic.lock.retain()

  private val loaderBus = Handle(io.loaderBmb)
  private val socketBus = Handle(socket.io.mem)
  ic.addMaster(accessRequirements = Handle(loaderBmbParam.access), bus = loaderBus)
  ic.addMaster(accessRequirements = Handle(socket.io.mem.p.access), bus = socketBus)

  private val romReq, globalMemReq, localMemReq, uartReq = Handle[BmbAccessParameter]
  private val romBus, globalMemBus, localMemBus, uartBus = Handle[Bmb]

  private val uartCap = BmbUartCtrl.getBmbCapabilities(
    BmbAccessCapabilities(addressWidth = BmbUartCtrl.addressWidth, dataWidth = 32)
  )

  ic.addSlave(
    accessCapabilities = Handle(BmbOnChipRam.busCapabilities(tp.romMemMap.size, memDataWidth)),
    accessRequirements = romReq,
    bus = romBus,
    mapping = Handle(tp.romMemMap)
  )
  ic.addSlave(
    accessCapabilities = Handle(BmbOnChipRam.busCapabilities(tp.globalMemMap.size, memDataWidth)),
    accessRequirements = globalMemReq,
    bus = globalMemBus,
    mapping = Handle(tp.globalMemMap)
  )
  ic.addSlave(
    accessCapabilities = Handle(BmbOnChipRam.busCapabilities(tp.localMemMap.size, memDataWidth)),
    accessRequirements = localMemReq,
    bus = localMemBus,
    mapping = Handle(tp.localMemMap)
  )
  ic.addSlave(
    accessCapabilities = Handle(uartCap),
    accessRequirements = uartReq,
    bus = uartBus,
    mapping = Handle(tp.uartMap)
  )

  private val allSlaves = Seq(romBus, globalMemBus, localMemBus, uartBus)
  ic.addConnection(loaderBus, allSlaves)
  ic.addConnection(socketBus, allSlaves)

  // Isolate socket at full throughput and loader via halfPipe; slaves already register rsp internally.
  ic.setPipelining(loaderBus)(cmdHalfRate = true, rspHalfRate = true)
  ic.setPipelining(socketBus)(cmdValid = true, cmdReady = true, rspValid = true, rspReady = true)

  ic.lock.release()

  // Keep slave instantiation after ic.lock.release() so *.get resolves finalized interconnect requirements.
  val rom = BmbOnChipRam(p = romReq.get.toBmbParameter(), size = tp.romMemMap.size)
  val globalMem = BmbOnChipRam(p = globalMemReq.get.toBmbParameter(), size = tp.globalMemMap.size)
  val localMem = BmbOnChipRam(p = localMemReq.get.toBmbParameter(), size = tp.localMemMap.size)
  val uart = BmbUartCtrl(config = uartCtrlMemoryMappedConfig, bmbParameter = uartReq.get.toBmbParameter())

  romBus.load(rom.io.bus)
  globalMemBus.load(globalMem.io.bus)
  localMemBus.load(localMem.io.bus)
  uartBus.load(uart.io.bus)
  uart.io.uart <> io.uart

  when(socket.io.mem.rsp.fire) {
    assert(socket.io.mem.rsp.isSuccess, "YavgSoc BMB decode/access error")
  }
}
