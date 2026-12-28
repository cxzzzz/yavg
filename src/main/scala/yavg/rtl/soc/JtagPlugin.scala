package yavg.rtl.soc

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.com.jtag.{Jtag, JtagTapInstructionCtrl}
import spinal.lib.system.debugger.{
  JtagBridge,
  JtagBridgeNoTap,
  SystemDebugger,
  SystemDebuggerConfig,
  SystemDebuggerRemoteBus
}
import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.plugin.FiberPlugin

/** Bridges a transport-agnostic [[SystemDebuggerRemoteBus]] onto a 32-bit BMB master port. */
class BmbSystemDebugger(c: SystemDebuggerConfig) extends Component {
  require(c.memDataWidth == 32, "BmbSystemDebugger only supports 32-bit data width")

  case class Context() extends Bundle {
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
    val remote = slave(SystemDebuggerRemoteBus(c))
    val bus = master(Bmb(bmbParam))
  }

  val debugger = new SystemDebugger(c)
  debugger.io.remote <> io.remote

  val mem = debugger.io.mem
  val wordIdx = UInt(c.memAddressWidth - 2 bits)
  val byteOff = UInt(2 bits)
  (wordIdx, byteOff) := mem.cmd.address

  val cmdCtx = Context()
  cmdCtx.isWrite := mem.cmd.wr
  cmdCtx.byteOff := byteOff

  // Enforce maximumPendingTransaction = 1 and completion ordering across consecutive ops under stalls.
  val pending = RegInit(False)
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

  val busRsp = io.bus.rsp.freeRun()
  val rspCtx = busRsp.context.as(Context())
  // SystemDebuggerDriver does not consume remote.rsp on writes, so swallow BMB write acks.
  mem.rsp.valid := busRsp.valid && !rspCtx.isWrite
  mem.rsp.payload := busRsp.data >> (rspCtx.byteOff @@ U(0, 3 bits))

  when(busRsp.fire) {
    assert(busRsp.isSuccess, "BmbSystemDebugger BMB decode/access error")
  }
}

trait SystemDebuggerService {
  def debugger: SystemDebugger
}

trait JtagService {
  def jtagIo: Jtag
}

trait JtagInstructionService {
  def jtagTckIo: Bool
  def jtagCtrlIo: JtagTapInstructionCtrl
}

abstract class SystemDebuggerPlugin(
    val dbgConfig: SystemDebuggerConfig = SystemDebuggerConfig()
) extends FiberPlugin with SystemDebuggerService {

  override def isolateComponent: Boolean = false

  val pre = during setup new Area {
    val masterPort = host[SocBusService].addMaster(
      targets = Set(SocBusCategory.MEM, SocBusCategory.MMIO)
    )
  }

  protected def buildRemote(): SystemDebuggerRemoteBus

  val logic = during build new Area {
    val bmbDebugger = new BmbSystemDebugger(dbgConfig)
    bmbDebugger.io.remote <> buildRemote()
    pre.masterPort.connect(bmbDebugger.io.bus.decouple(cmd = true))
  }

  override def debugger: SystemDebugger = logic.bmbDebugger.debugger
}

/** 4-wire JTAG debugger plugin with an internal soft TAP (`JtagBridge`). */
class JtagPlugin(
    dbgConfig: SystemDebuggerConfig = SystemDebuggerConfig()
) extends SystemDebuggerPlugin(dbgConfig) with JtagService {

  lazy val jtagIo: Jtag = host.rework {
    slave(Jtag()).setWeakName("io_jtag")
  }

  override protected def buildRemote(): SystemDebuggerRemoteBus = {
    val jtagBridge = new JtagBridge(dbgConfig)
    jtagBridge.io.jtag <> jtagIo
    jtagBridge.io.remote
  }
}

/** Tunneled JTAG debugger plugin (`JtagBridgeNoTap`) for vendor hard TAPs (GW_JTAG, BSCANE2, etc.). */
class JtagInstructionPlugin(
    dbgConfig: SystemDebuggerConfig = SystemDebuggerConfig(),
    val ignoreWidth: Int = 0
) extends SystemDebuggerPlugin(dbgConfig) with JtagInstructionService {

  lazy val jtagCtrlIo: JtagTapInstructionCtrl = host.rework {
    slave(JtagTapInstructionCtrl()).setWeakName("io_jtagCtrl")
  }

  lazy val jtagTckIo: Bool = host.rework {
    (in Bool ()).setWeakName("io_jtagTck")
  }

  override protected def buildRemote(): SystemDebuggerRemoteBus = {
    val jtagBridge = new JtagBridgeNoTap(dbgConfig, ClockDomain(jtagTckIo), ignoreWidth)
    jtagBridge.io.ctrl <> jtagCtrlIo
    jtagBridge.io.remote
  }
}
