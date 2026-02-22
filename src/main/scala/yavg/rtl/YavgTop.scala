package yavg.rtl

import spinal.core._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared, Axi4SharedArbiter, Axi4SharedDecoder, Axi4SharedOnChipRam, Axi4SlaveFactory}
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.com.jtag.Jtag
import spinal.lib._
import spinal.lib.system.debugger.{JtagAxi4SharedDebugger, SystemDebugger, SystemDebuggerConfig}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.BaseDcrs
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}

import spinal.core.sim._
import spinal.lib.com.jtag.sim.JtagDriver

import scala.collection.mutable

class YavgSysCtrl(sysDbgConfig: SystemDebuggerConfig,
                  sysCtrlMap: SizeMapping,
                  cp: YavgCoreParam
                 ) extends Component {
  val axiConfig = sysDbgConfig.getMemAxi4SharedConfig

  val io = new Bundle {
    val jtag = slave(Jtag())
    val axi = master(Axi4Shared(axiConfig))
    val baseDcrs = master(Stream(new BaseDcrs(cp.xlen)))
  }

  val sysDbg = new JtagAxi4SharedDebugger(sysDbgConfig)
  io.jtag <> sysDbg.io.jtag

  assert(sysCtrlMap.base + sysCtrlMap.size == (1L << axiConfig.addressWidth),
    s"sysCtrlMemMap must be located at the end of the address space"
  )
  val defaultMemMap = SizeMapping(0L, sysCtrlMap.base)
  val axiDecoder = new Axi4SharedDecoder(axiConfig, readDecodings = Seq(), writeDecodings = Seq(),
    sharedDecodings = Seq(
      sysCtrlMap,
      defaultMemMap
    )
  )
  axiDecoder.rework {
    assert(axiDecoder.pendingError === False, "axi decoder error")
  }

  sysDbg.io.axi <> axiDecoder.io.input

  val sysAxi = axiDecoder.io.sharedOutputs(0).toAxi4()
  val defaultAxiShared = axiDecoder.io.sharedOutputs(1)
  defaultAxiShared <> io.axi

  // baseDcrs
  val axiSlaveFactory = new Axi4SlaveFactory(sysAxi.toFullConfig())
  io.baseDcrs.valid.setAsReg() init False
  axiSlaveFactory.write(io.baseDcrs.valid, address = sysCtrlMap.base + 0)
  when(io.baseDcrs.fire){
    io.baseDcrs.valid := False
  }
  axiSlaveFactory.read(io.baseDcrs.ready, address = sysCtrlMap.base + 0)

  io.baseDcrs.payload.setAsReg()
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupPC, address = sysCtrlMap.base + 4)
  axiSlaveFactory.readAndWriteMultiWord(io.baseDcrs.payload.startupArg, address = sysCtrlMap.base + 4 + (io.baseDcrs.startupPC.getWidth / 8))
}

class YavgTop(val tp: YavgTopParam, coreGen: (YavgCoreParam)=> YavgCore) extends Component {
  val sp = tp.socketParam
  val cp = sp.coreParam

  val io = new Bundle {
    val jtag = slave(Jtag())
  }

  val memDataWidth = cp.xlen

  val sysCtrl = new YavgSysCtrl(new SystemDebuggerConfig(
      memAddressWidth = cp.addrWidth,
      memDataWidth = memDataWidth,
      remoteCmdWidth = 1),
      sysCtrlMap = tp.sysCtrlMap,
      cp = cp
  )

  sysCtrl.io.jtag <> io.jtag

  val socket = new YavgSocket(tp.socketParam, coreGen)
  socket.io.baseDcrs << sysCtrl.io.baseDcrs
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
  axiArbiter.io.sharedInputs(0) << sysCtrl.io.axi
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
  val memMaps = mutable.LinkedHashMap(
    tp.romMemMap -> rom,
    tp.globalMemMap -> globalMem,
    tp.localMemMap -> localMem,
  )

  val axiDecoder = new Axi4SharedDecoder(axiArbiter.outputConfig, readDecodings = Seq(), writeDecodings = Seq(),sharedDecodings =
    memMaps.keys.toSeq
  )
  axiDecoder.rework {
    assert(axiDecoder.pendingError === False, "axi decoder error")
  }

  axiArbiter.io.output >> axiDecoder.io.input
  for((mem, i) <- memMaps.values.zipWithIndex) axiDecoder.io.sharedOutputs(i) >> mem.io.axi
}

object YavgTopMain extends App {
  val tp = YavgTopParam()
  SpinalVerilog(new YavgTop(tp, (cp) => YavgCore.default(cp)))
}

