package yavg.rtl.board.gowin

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.misc.pipeline.Payload
import yavg.rtl.lib.CtrlArea
import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

/** Parameters for Gowin DDR3 Memory Interface Native App port (1:4 clock ratio, BL8). */
case class GowinDdr3AppConfig(
    addrWidth: Int = 29,
    dataWidth: Int = 256,
    burstLen: Int = 8
) {
  require(dataWidth % 8 == 0 && isPow2(dataWidth), s"dataWidth must be a power-of-2 multiple of 8, got $dataWidth")
  require(isPow2(burstLen), s"burstLen must be a power of 2, got $burstLen")

  def maskWidth: Int = dataWidth / 8
  def addrShift: Int = log2Up(burstLen)
}

object GowinDdr3Cmd {
  object Opcode {
    def WRITE: Bits = B"3'b000"
    def READ: Bits = B"3'b001"
  }
}

case class GowinDdr3Cmd(cfg: GowinDdr3AppConfig) extends Bundle {
  val opcode = Bits(3 bits)
  val address = UInt(cfg.addrWidth bits)
  val burst = Bool()
}

case class GowinDdr3WriteData(cfg: GowinDdr3AppConfig) extends Bundle {
  val data = Bits(cfg.dataWidth bits)
  val mask = Bits(cfg.maskWidth bits)
}

/** Gowin DDR3 Memory Interface Native App bus modeled with SpinalHDL `Stream`/`Flow` channels. */
case class GowinDdr3App(cfg: GowinDdr3AppConfig) extends Bundle with IMasterSlave {
  val cmd = Stream(GowinDdr3Cmd(cfg))
  val write = Stream(Fragment(GowinDdr3WriteData(cfg)))
  val read = Flow(Fragment(Bits(cfg.dataWidth bits)))
  val calibDone = Bool()

  override def asMaster(): Unit = {
    master(cmd, write)
    slave(read)
    in(calibDone)
  }
}

/** Internal 1:1 equal-width protocol translator from BMB to Gowin DDR3 Native App.
  *
  * Guarantees zero `read` FIFO overflow by sizing `rspMetaFifo` and `rdDataFifo` identically:
  * every in-flight read holds a `rspMetaFifo` entry until `io.bmb.rsp.fire` pops both FIFOs.
  */
class BmbToGowinDdr3App(
    val bmbParam: BmbParameter,
    val ddrCfg: GowinDdr3AppConfig,
    val pendingDepth: Int = 16
) extends Component {
  require(
    bmbParam.access.dataWidth == ddrCfg.dataWidth,
    s"BmbToGowinDdr3App requires equal data widths: bmb=${bmbParam.access.dataWidth}, ddr=${ddrCfg.dataWidth}"
  )
  require(isPow2(pendingDepth) && pendingDepth >= 2, s"pendingDepth must be a power of 2 >= 2, got $pendingDepth")

  val io = new Bundle {
    val bmb = slave(Bmb(bmbParam))
    val ddr = master(GowinDdr3App(ddrCfg))
  }

  val access = bmbParam.access
  val wordShift = log2Up(access.byteCount)

  case class RspMeta() extends Bundle {
    val isWrite = Bool()
    val last = Bool()
    val source = UInt(access.sourceWidth bits)
    val context = Bits(access.contextWidth bits)
  }

  val rspMetaFifo = StreamFifo(RspMeta(), depth = pendingDepth)
  val rdDataFifo = StreamFifo(Bits(ddrCfg.dataWidth bits), depth = pendingDepth)

  // Capture DDR3 read returns (no backpressure on rd_data_valid; bounded by rspMetaFifo depth).
  val rdOverflow = Bool()
  rdDataFifo.io.push.translateFrom(io.ddr.read.toStream(rdOverflow)) { (dst, src) =>
    dst := src.fragment
  }
  assert(!rdOverflow, "BmbToGowinDdr3App rdDataFifo overflow")

  val cmdArea = new PipelineArea {
    val issueCtrl = CtrlLink()
    val IN_CMD = Payload(Fragment(BmbCmd(bmbParam)))

    // Cut timing path between upstream BmbCcFifo/BmbUpSizer and DDR3 ready / rspMetaFifo.
    issueCtrl.up.driveFrom(io.bmb.cmd.decouple()) { (node, cmd) =>
      node(IN_CMD) := cmd
    }
    issueCtrl.down.ready := True
    collectedLinks += issueCtrl

    val issue = new issueCtrl.Area {
      val bmbCmd = this(IN_CMD)
      val isWrite = if (access.canWrite && access.canRead) bmbCmd.isWrite else Bool(access.canWrite)
      val beatsMinusOne = bmbCmd.transferBeatCountMinusOne
      val beatIdx = Reg(UInt(beatsMinusOne.getWidth bits)) init 0
      val isLastBeat = isWrite ? bmbCmd.last | (beatIdx === beatsMinusOne)

      rspMetaFifo.io.push.setIdle()

      // Gowin DDR3 requires write cmd_en and wr_data_en to assert together only when both are ready.
      val ddrReady = io.ddr.cmd.ready && (!isWrite || io.ddr.write.ready)
      haltWhen(!io.ddr.calibDone || !ddrReady)
      // Read bursts arrive as a single BMB cmd; replicate it in-place until every beat is issued.
      duplicateWhen(!isWrite && !isLastBeat)

      val wordIdx = bmbCmd.address(access.addressWidth - 1 downto wordShift) + beatIdx.resized
      io.ddr.cmd.valid := down.isFiring
      io.ddr.cmd.opcode := isWrite ? GowinDdr3Cmd.Opcode.WRITE | GowinDdr3Cmd.Opcode.READ
      io.ddr.cmd.address := (wordIdx << ddrCfg.addrShift).resized
      io.ddr.cmd.burst := False

      io.ddr.write.valid := down.isFiring && isWrite
      io.ddr.write.fragment.data := (if (access.canWrite) bmbCmd.data else B(0, ddrCfg.dataWidth bits))
      // Gowin wr_data_mask is active-high mask (1 = masked), opposite of BMB active-high byte enable.
      io.ddr.write.fragment.mask := (if (access.canWrite && access.canMask) ~bmbCmd.mask else B(0, ddrCfg.maskWidth bits))
      io.ddr.write.last := True

      when(!isWrite || bmbCmd.last) {
        put(rspMetaFifo.io.push, synchronous = true)(
          isWrite = isWrite,
          last = isWrite ? True | isLastBeat,
          source = bmbCmd.source,
          context = bmbCmd.context
        )
      }

      when(down.isFiring) {
        beatIdx := (isLastBeat ? U(0) | (beatIdx + 1)).resized
      }
    }

    build()
  }

  val rsp = new CtrlArea {
    val meta = get(rspMetaFifo.io.pop)
    val rdata = B(0, ddrCfg.dataWidth bits)
    when(!meta.isWrite) {
      rdata := get(rdDataFifo.io.pop)
    }

    put(io.bmb.rsp, synchronous = true) { r =>
      r.opcode := Bmb.Rsp.Opcode.SUCCESS
      r.last := meta.last
      r.source := meta.source
      r.context := meta.context
      if (access.canRead) r.data := rdata
    }
  }
}

/** Complete BMB-to-Gowin DDR3 bridge composing clock-domain crossing (`BmbCcFifo`),
  * parameterized width adaptation (`BmbUpSizerBridge` / `BmbDownSizerBridge`), and
  * [[BmbToGowinDdr3App]].
  */
class BmbToGowinDdr3Bridge(
    val inputParam: BmbParameter,
    val ddrCfg: GowinDdr3AppConfig,
    val inputCd: ClockDomain,
    val ddrCd: ClockDomain,
    val ccDepth: Int = 8,
    val pendingDepth: Int = 16
) extends Component {
  val io = new Bundle {
    val input = slave(Bmb(inputParam))
    val ddr = master(GowinDdr3App(ddrCfg))
  }

  // Cross clock domain on the narrower input bus first to minimize CDC FIFO area.
  val ccFifo = BmbCcFifo(
    p = inputParam,
    cmdDepth = ccDepth,
    rspDepth = ccDepth,
    inputCd = inputCd,
    outputCd = ddrCd
  )
  ccFifo.io.input << io.input

  val ddrArea = ddrCd on new Area {
    val inWidth = inputParam.access.dataWidth
    val ddrWidth = ddrCfg.dataWidth

    // Register ccFifo BSRAM read output before BmbUpSizerBridge to give 100 MHz ddr_clk clean margin.
    val ccOut = ccFifo.io.output.pipelined(cmdValid = true)

    val adapted: Bmb =
      if (inWidth < ddrWidth) {
        val outParam = BmbUpSizerBridge.outputParameterFrom(inputParam.access, ddrWidth).toBmbParameter()
        val up = BmbUpSizerBridge(inputParam, outParam)
        up.io.input << ccOut
        up.io.output
      } else if (inWidth > ddrWidth) {
        val outParam = BmbDownSizerBridge.outputParameterFrom(inputParam.access, ddrWidth).toBmbParameter()
        val down = BmbDownSizerBridge(inputParam, outParam)
        down.io.input << ccOut
        down.io.output
      } else {
        ccOut
      }

    val app = new BmbToGowinDdr3App(adapted.p, ddrCfg, pendingDepth = pendingDepth)
    app.io.bmb << adapted
    app.io.ddr <> io.ddr
  }
}
