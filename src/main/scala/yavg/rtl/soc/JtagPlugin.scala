package yavg.rtl.soc

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.com.jtag.Jtag
import spinal.lib.system.debugger.{JtagBridge, SystemDebugger, SystemDebuggerConfig}
import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.plugin.FiberPlugin

class JtagBmbDebugger(c: SystemDebuggerConfig) extends Component {
  require(c.memDataWidth == 32, "JtagBmbDebugger only supports 32-bit data width")

  private case class Context() extends Bundle {
    val isWrite = Bool()
    val byteOff = UInt(2 bits)
  }

  val bmbParam: BmbParameter = BmbAccessParameter(c.memAddressWidth, c.memDataWidth)
    .addSources(
      1,
      BmbSourceParameter(
        contextWidth = Context().getBitsWidth,
        lengthWidth = 2,
        alignment = BmbParameter.BurstAlignement.LENGTH,
        maximumPendingTransaction = 1
      )
    )
    .toBmbParameter()

  val io = new Bundle {
    val jtag = slave(Jtag())
    val bus = master(Bmb(bmbParam))
  }

  val jtagBridge = new JtagBridge(c)
  jtagBridge.io.jtag <> io.jtag

  val debugger = new SystemDebugger(c)
  debugger.io.remote <> jtagBridge.io.remote

  private val mem = debugger.io.mem
  private val wordIdx = UInt(c.memAddressWidth - 2 bits)
  private val byteOff = UInt(2 bits)
  (wordIdx, byteOff) := mem.cmd.address

  private val cmdCtx = Context()
  cmdCtx.isWrite := mem.cmd.wr
  cmdCtx.byteOff := byteOff

  // Enforce maximumPendingTransaction = 1 and completion ordering across consecutive JTAG ops under stalls.
  private val pending = RegInit(False)
  pending.setWhen(io.bus.cmd.fire)
  pending.clearWhen(io.bus.rsp.fire)

  io.bus.cmd.arbitrationFrom(mem.cmd.haltWhen(pending))
  io.bus.cmd.source := 0
  when(mem.cmd.wr) {
    io.bus.cmd.setWrite()
  } otherwise {
    io.bus.cmd.setRead()
  }
  io.bus.cmd.address := wordIdx @@ U(0, 2 bits)
  io.bus.cmd.length := 3
  io.bus.cmd.data := mem.cmd.data
  io.bus.cmd.mask := mem.cmd.size.mux(
    U(0) -> B"0001",
    U(1) -> B"0011",
    default -> B"1111"
  ) |<< byteOff
  io.bus.cmd.context := cmdCtx.asBits
  io.bus.cmd.last := True

  private val busRsp = io.bus.rsp.freeRun()
  private val rspCtx = busRsp.context.as(Context())
  // SystemDebuggerDriver does not consume remote.rsp on writes, so swallow BMB write acks.
  mem.rsp.valid := busRsp.valid && !rspCtx.isWrite
  mem.rsp.payload := busRsp.data >> (rspCtx.byteOff @@ U(0, 3 bits))

  when(busRsp.fire) {
    assert(busRsp.isSuccess, "JtagBmbDebugger BMB decode/access error")
  }
}

trait JtagService {
  def jtagIo: Jtag
  def debugger: JtagBmbDebugger
}

class JtagPlugin(val dbgConfig: SystemDebuggerConfig = SystemDebuggerConfig())
    extends FiberPlugin with JtagService {

  override def isolateComponent: Boolean = false

  val pre = during setup new Area {
    val masterPort = host[SocBusService].addMaster(
      targets = Set(SocBusCategory.MEM, SocBusCategory.MMIO)
    )
  }

  lazy val jtagIo: Jtag = host.rework {
    slave(Jtag()).setWeakName("io_jtag")
  }

  val logic = during build new Area {
    val debugger = new JtagBmbDebugger(dbgConfig)
    debugger.io.jtag <> jtagIo
    pre.masterPort.connect(debugger.io.bus.decouple(cmd = true))
  }

  override def debugger: JtagBmbDebugger = logic.debugger
}
