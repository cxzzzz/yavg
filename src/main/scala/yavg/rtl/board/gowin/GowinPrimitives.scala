package yavg.rtl.board.gowin

import spinal.core._
import spinal.lib._
import spinal.lib.com.jtag.{Jtag, JtagTapInstructionCtrl}

/** Physical pin bundle for a Gowin DDR3 Memory Interface (default: 32-bit DQ, 1 GiB). */
case class GowinDdr3Pins(
    rowWidth: Int = 15,
    bankWidth: Int = 3,
    dqWidth: Int = 32
) extends Bundle {
  val dmWidth = dqWidth / 8
  val dqsWidth = dqWidth / 8

  val addr = out Bits (rowWidth bits)
  val bank = out Bits (bankWidth bits)
  val cs = out Bool ()
  val ras = out Bool ()
  val cas = out Bool ()
  val we = out Bool ()
  val ck = out Bool ()
  val ck_n = out Bool ()
  val cke = out Bool ()
  val odt = out Bool ()
  val reset_n = out Bool ()
  val dm = out Bits (dmWidth bits)
  val dq = inout(Analog(Bits(dqWidth bits)))
  val dqs = inout(Analog(Bits(dqsWidth bits)))
  val dqs_n = inout(Analog(Bits(dqsWidth bits)))
}

/** Gowin PLL_ADV wrapper (`Gowin_PLL`): 50 MHz input -> clkout1 (50 MHz) + clkout0/2 (400 MHz). */
class GowinPll extends BlackBox {
  setBlackBoxName("Gowin_PLL")
  noIoPrefix()

  val io = new Bundle {
    val clkin = in Bool ()
    val init_clk = in Bool ()
    val enclk0 = in Bool ()
    val enclk1 = in Bool ()
    val enclk2 = in Bool ()
    val reset = in Bool ()
    val clkout0 = out Bool ()
    val clkout1 = out Bool ()
    val clkout2 = out Bool ()
    val lock = out Bool ()
  }
}

/** Gowin `DDR3_Memory_Interface_Top` IP blackbox with SpinalHDL `Stream`/`Flow` App & pin bundles.
  *
  * Leaf signals are explicitly renamed to Gowin's generated IP Verilog port names so callers
  * connect directly with `u_ddr3.io.app <> adapter.io.ddr` and `u_ddr3.io.pins <> io.ddr`.
  */
class GowinDdr3(
    val appCfg: GowinDdr3AppConfig = GowinDdr3AppConfig(addrWidth = 29, dataWidth = 256),
    val rowWidth: Int = 15,
    val bankWidth: Int = 3,
    val dqWidth: Int = 32
) extends BlackBox {
  setBlackBoxName("DDR3_Memory_Interface_Top")
  noIoPrefix()

  val io = new Bundle {
    val clk = in Bool ()
    val memory_clk = in Bool ()
    val pll_lock = in Bool ()
    val rst_n = in Bool ()
    val pll_stop = out Bool ()
    val clk_out = out Bool ()
    val ddr_rst = out Bool ()

    val sr_req = in Bool ()
    val ref_req = in Bool ()
    val sr_ack = out Bool ()
    val ref_ack = out Bool ()

    val app = slave(GowinDdr3App(appCfg))
    val pins = GowinDdr3Pins(rowWidth = rowWidth, bankWidth = bankWidth, dqWidth = dqWidth)
  }

  // Map structured Bundle leaves onto Gowin's exact DDR3_Memory_Interface_Top Verilog port names.
  addPrePopTask { () =>
    io.app.cmd.valid.setName("cmd_en")
    io.app.cmd.ready.setName("cmd_ready")
    io.app.cmd.opcode.setName("cmd")
    io.app.cmd.address.setName("addr")
    io.app.cmd.burst.setName("burst")

    io.app.write.valid.setName("wr_data_en")
    io.app.write.ready.setName("wr_data_rdy")
    io.app.write.fragment.data.setName("wr_data")
    io.app.write.fragment.mask.setName("wr_data_mask")
    io.app.write.last.setName("wr_data_end")

    io.app.read.valid.setName("rd_data_valid")
    io.app.read.fragment.setName("rd_data")
    io.app.read.last.setName("rd_data_end")

    io.app.calibDone.setName("init_calib_complete")

    io.pins.addr.setName("O_ddr_addr")
    io.pins.bank.setName("O_ddr_ba")
    io.pins.cs.setName("O_ddr_cs_n")
    io.pins.ras.setName("O_ddr_ras_n")
    io.pins.cas.setName("O_ddr_cas_n")
    io.pins.we.setName("O_ddr_we_n")
    io.pins.ck.setName("O_ddr_clk")
    io.pins.ck_n.setName("O_ddr_clk_n")
    io.pins.cke.setName("O_ddr_cke")
    io.pins.odt.setName("O_ddr_odt")
    io.pins.reset_n.setName("O_ddr_reset_n")
    io.pins.dm.setName("O_ddr_dqm")
    io.pins.dq.setName("IO_ddr_dq")
    io.pins.dqs.setName("IO_ddr_dqs")
    io.pins.dqs_n.setName("IO_ddr_dqs_n")
  }
}

/** Gowin internal JTAG TAP primitive (`GW_JTAG`) exposing USER1 (`ER1`, IR=0x42) and USER2 (`ER2`, IR=0x43). */
class GowinJtag extends BlackBox {
  setBlackBoxName("GW_JTAG")
  noIoPrefix()

  val io = new Bundle {
    val pads = slave(Jtag())
    val tck_o = out Bool ()
    val tdi_o = out Bool ()
    val test_logic_reset_o = out Bool ()
    val run_test_idle_er1_o = out Bool ()
    val run_test_idle_er2_o = out Bool ()
    val shift_dr_capture_dr_o = out Bool ()
    val pause_dr_o = out Bool ()
    val update_dr_o = out Bool ()
    val enable_er1_o = out Bool ()
    val enable_er2_o = out Bool ()
    val tdo_er1_i = in Bool ()
    val tdo_er2_i = in Bool ()
  }

  addPrePopTask { () =>
    io.pads.tck.setName("tck_pad_i")
    io.pads.tms.setName("tms_pad_i")
    io.pads.tdi.setName("tdi_pad_i")
    io.pads.tdo.setName("tdo_pad_o")
  }

  /** Adapt `ER1` (chain=1, IR=0x42) or `ER2` (chain=2, IR=0x43) to a SpinalHDL [[JtagTapInstructionCtrl]]. */
  def toJtagTapInstructionCtrl(chain: Int = 1): (Bool, JtagTapInstructionCtrl) = {
    require(chain == 1 || chain == 2, s"GowinJtag chain must be 1 (ER1) or 2 (ER2), got $chain")

    val ctrl = JtagTapInstructionCtrl()
    val enable = if (chain == 1) io.enable_er1_o else io.enable_er2_o
    io.tdo_er1_i := (if (chain == 1) ctrl.tdo else False)
    io.tdo_er2_i := (if (chain == 2) ctrl.tdo else False)

    ClockDomain(io.tck_o) on new Area {
      val shiftCaptureD = RegNext(io.shift_dr_capture_dr_o)
      ctrl.tdi := io.tdi_o
      ctrl.enable := enable
      ctrl.capture := enable && !shiftCaptureD && io.shift_dr_capture_dr_o
      ctrl.shift := enable && shiftCaptureD && io.shift_dr_capture_dr_o
      ctrl.update := enable && io.update_dr_o
      // GW_JTAG test_logic_reset_o stays stuck high on Gowin silicon; tie reset inactive.
      ctrl.reset := False
    }

    (io.tck_o, ctrl)
  }
}
