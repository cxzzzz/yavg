package yavg.rtl

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared, Axi4SharedArbiter, Axi4SharedDecoder, Axi4SharedOnChipRam}
import spinal.lib.com.uart.{Uart, UartCtrlMemoryMappedConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgTopParam}

import scala.collection.mutable
import scala.language.postfixOps

class YavgSoc(val tp: YavgTopParam,
              coreGen: YavgCoreParam => YavgCore,
              loaderAxiConfig: Axi4Config,
              uartCtrlMemoryMappedConfig: UartCtrlMemoryMappedConfig) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam
  val memDataWidth = cp.xlen

  val io = new Bundle {
    val loaderAxi = slave(Axi4Shared(loaderAxiConfig))
    val baseDcrs = slave(Stream(new BaseDcrs(cp.xlen)))
    val uart = master(Uart(
      ctsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.ctsGen,
      rtsGen = uartCtrlMemoryMappedConfig.uartCtrlConfig.rtsGen
    ))
  }

  val socket = new YavgSocket(tp.socketParam, coreGen)
  socket.io.baseDcrs << io.baseDcrs
  val socketMemBus = socket.io.mem.toAxi4Shared().pipelined(
    arw = StreamPipe.FULL,
    w = StreamPipe.FULL,
    b = StreamPipe.FULL,
    r = StreamPipe.FULL,
  )

  val axiArbiter = new Axi4SharedArbiter(
    socketMemBus.config.copy(idWidth = socketMemBus.config.idWidth + log2Up(2)),
    readInputsCount = 0, writeInputsCount = 0, sharedInputsCount = 2,
    routeBufferSize = 4
  )
  axiArbiter.io.sharedInputs(0) << io.loaderAxi
  axiArbiter.io.sharedInputs(1) << socketMemBus

  val rom = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.romMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )
  val globalMem = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.globalMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )
  val localMem = new Axi4SharedOnChipRam(dataWidth = memDataWidth,
    byteCount = tp.localMemMap.size, idWidth = axiArbiter.outputConfig.idWidth
  )

  val uart = new Axi4SharedUartCtrl(config = uartCtrlMemoryMappedConfig,
    axiConfig = axiArbiter.outputConfig, sizeMapping = tp.uartMap
  )
  uart.io.uart <> io.uart

  val memMaps = mutable.LinkedHashMap(
    tp.romMemMap -> rom.io.axi,
    tp.globalMemMap -> globalMem.io.axi,
    tp.localMemMap -> localMem.io.axi,
    tp.uartMap -> uart.io.axi,
  )

  val axiDecoder = new Axi4SharedDecoder(axiArbiter.outputConfig,
    readDecodings = Seq(), writeDecodings = Seq(), sharedDecodings = memMaps.keys.toSeq
  )
  axiDecoder.rework {
    assert(axiDecoder.pendingError === False, "axi decoder error")
  }

  axiArbiter.io.output.pipelined(
    arw = StreamPipe.FULL,
    w = StreamPipe.FULL,
    b = StreamPipe.FULL,
    r = StreamPipe.FULL,
  ) >> axiDecoder.io.input
  for((memBus, i) <- memMaps.values.zipWithIndex) axiDecoder.io.sharedOutputs(i) >> memBus
}
