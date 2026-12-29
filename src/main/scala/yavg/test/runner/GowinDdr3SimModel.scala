package yavg.test.runner

import scala.collection.mutable

import spinal.core.ClockDomain
import spinal.core.sim._
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.board.gowin.GowinDdr3App

/** Timing and structural parameters for [[GowinDdr3SimModel]] (in 100 MHz `ddr_clk` cycles).
  *
  * Defaults match the gate-level extraction of Tang Console 138K `DDR3_Memory_Interface_Top`
  * (400 MHz memory_clk, 1:4 ratio, 32-bit DQ, BL8 = 32B/burst, 1 GiB, `MODE4`).
  */
case class GowinDdr3SimConfig(
    calibCycles: Int = 16,
    cmdQueueDepth: Int = 8,
    cmdFullThreshold: Int = 5,
    wrQueueDepth: Int = 16,
    wrAlmostFullThreshold: Int = 14,
    // Exact gwmc_bank_ctrl counter reload values (100 MHz ddr_clk):
    tRcdLoad: Int = 1, // 2 cycles (20 ns)
    tRpLoad: Int = 1, // 2 cycles (20 ns)
    tRasLoad: Int = 3, // 4 cycles (40 ns)
    tFawWindow: Int = 4, // max 4 ACTs in 4 cycles (40 ns)
    tRtpLoad: Int = 1, // 2 cycles (20 ns)
    tRtwLoad: Int = 1, // 2 cycles (total R->W spacing = 3 cycles)
    tWtpLoad: Int = 4, // 5 cycles (50 ns)
    tWtrLoad: Int = 3, // 4 cycles (total W->R spacing = 5 cycles)
    tRefiCycles: Int = 760, // prescaler(20) * refresh_timer(38) = 7.60 us
    tRfcLoad: Int = 25, // 26 cycles (260 ns)
    enableRefresh: Boolean = true,
    // Constant MC->PHY->DRAM->PHY->rd_data_valid pipeline latency (ddr_clk cycles),
    // calibrated on Tang Console 138K silicon (71-case sweep: 0.99% mean / 7.44% max cycle error).
    phyReadLatency: Int = 22,
    // Models gwmc_bank_ctrl GWMCST_WP2AW_s60: any bank_change forces PRE + ACT.
    strictBankChangePrecharge: Boolean = true,
    // Optional extra random backpressure on cmd_ready / wr_data_rdy for protocol stress verification.
    randomBackpressureProb: Double = 0.0,
    randomSeed: Int = 42
)

/** Sparse 32B-line backing store supporting the full 1 GiB DDR3 space with minimal JVM heap. */
class SparseDdr3Mem {
  private val words = mutable.HashMap.empty[Long, BigInt]

  def read(byteAddr: Long, byteCount: Int): BigInt = {
    require(byteCount == 32 && (byteAddr & 31L) == 0L, s"Expected 32B-aligned access, got addr=0x${byteAddr.toHexString}, bytes=$byteCount")
    words.getOrElse(byteAddr, BigInt(0))
  }

  def write(byteAddr: Long, byteCount: Int, data: BigInt, activeHighByteEnable: BigInt): Unit = {
    require(byteCount == 32 && (byteAddr & 31L) == 0L, s"Expected 32B-aligned access, got addr=0x${byteAddr.toHexString}, bytes=$byteCount")
    val prev = words.getOrElse(byteAddr, BigInt(0))
    var merged = prev
    var b = 0
    while (b < 32) {
      if (activeHighByteEnable.testBit(b)) {
        val shift = b * 8
        val byteMask = BigInt(0xff) << shift
        merged = (merged & ~byteMask) | (data & byteMask)
      }
      b += 1
    }
    words.put(byteAddr, merged)
  }
}

/** Cycle-accurate simulation model of Gowin `DDR3_Memory_Interface_Top` at the [[GowinDdr3App]] boundary.
  *
  * Implements:
  *   1. Built-in Gowin Native App protocol assertions (calibration gating, `wr_data_en -> wr_data_end`,
  *      BL8 alignment, opcode validity, write-data FIFO sync, and backpressure payload stability).
  *   2. Exact gate-level-derived `gw_cmd0` + `wr_fifo` + `gwmc_bank_ctrl` single-FSM scheduler,
  *      all JEDEC/Gowin timing counters, periodic auto-refresh (`tREFI`/`tRFC`), and calibrated
  *      `phyReadLatency`.
  */
object GowinDdr3SimModel {

  class Handle(val cfg: GowinDdr3SimConfig) {
    var readCmdCount: Long = 0
    var writeCmdCount: Long = 0
    var actCount: Long = 0
    var preCount: Long = 0
    var refCount: Long = 0
    var rowHitCount: Long = 0
    var rowConflictCount: Long = 0
    var bankChangeCount: Long = 0
    var totalDdrCycles: Long = 0

    def resetStats(): Unit = {
      readCmdCount = 0
      writeCmdCount = 0
      actCount = 0
      preCount = 0
      refCount = 0
      rowHitCount = 0
      rowConflictCount = 0
      bankChangeCount = 0
      totalDdrCycles = 0
    }
  }

  private sealed trait FsmState
  private object FsmState {
    case object IDLE extends FsmState
    case object ACT_RD extends FsmState
    case object ACT2RD extends FsmState
    case object READ extends FsmState
    case object ACT_WR extends FsmState
    case object ACT2WR extends FsmState
    case object WRITE extends FsmState
    case object R2W extends FsmState
    case object W2R extends FsmState
    case object RP2AR extends FsmState
    case object RP2AW extends FsmState
    case object WP2AR extends FsmState
    case object WP2AW extends FsmState
    case object RP2REF extends FsmState
    case object WP2REF extends FsmState
    case object REF extends FsmState
  }

  private case class CmdEntry(
      isWrite: Boolean,
      bank: Int,
      row: Int,
      col: Int,
      byteAddr: Long,
      rowChange: Boolean,
      bankChange: Boolean
  )

  private case class WriteEntry(data: BigInt, gowinMask: BigInt)
  private case class PendingRead(readyCycle: Long, data: BigInt)

  def attach(app: GowinDdr3App, cd: ClockDomain, mem: MemPlugin): Handle =
    attach(app, cd, mem, GowinDdr3SimConfig())

  def attach(app: GowinDdr3App, cd: ClockDomain, mem: MemPlugin, cfg: GowinDdr3SimConfig): Handle =
    attach(
      app = app,
      cd = cd,
      readBurst = (byteAddr, bytes) => mem.read(byteAddr, bytes),
      writeBurst = (byteAddr, bytes, data, byteEnable) => mem.write(byteAddr, bytes, data, strb = byteEnable),
      cfg = cfg
    )

  def attachSparse(
      app: GowinDdr3App,
      cd: ClockDomain,
      cfg: GowinDdr3SimConfig = GowinDdr3SimConfig()
  ): (Handle, SparseDdr3Mem) = {
    val mem = new SparseDdr3Mem
    val h = attach(
      app = app,
      cd = cd,
      readBurst = (byteAddr, bytes) => mem.read(byteAddr, bytes),
      writeBurst = (byteAddr, bytes, data, byteEnable) => mem.write(byteAddr, bytes, data, byteEnable),
      cfg = cfg
    )
    (h, mem)
  }

  def attach(
      app: GowinDdr3App,
      cd: ClockDomain,
      readBurst: (Long, Int) => BigInt,
      writeBurst: (Long, Int, BigInt, BigInt) => Unit,
      cfg: GowinDdr3SimConfig = GowinDdr3SimConfig()
  ): Handle = {
    val handle = new Handle(cfg)
    val burstBytes = app.cfg.dataWidth / 8 // 32
    val fullByteMask = (BigInt(1) << burstBytes) - 1
    val rng = new scala.util.Random(cfg.randomSeed)

    fork {
      // Initialize outputs driven into DUT
      app.calibDone #= false
      app.cmd.ready #= false
      app.write.ready #= false
      app.read.valid #= false
      app.read.fragment #= 0
      app.read.last #= true

      var cycle = 0L
      var calibDone = false

      // Protocol backpressure stability trackers
      var prevCmdStalled = false
      var prevCmdOpcode = 0
      var prevCmdAddr = 0L
      var prevWrStalled = false
      var prevWrData = BigInt(0)
      var prevWrMask = BigInt(0)
      var prevWrEnd = false

      // 1-cycle input registration (app_en / app_cmd / app_addr, wr_wrbuf / wr_buf_din)
      var regAppEn = false
      var regAppIsWrite = false
      var regAppAddr = 0L

      var regWrEn = false
      var regWrData = BigInt(0)
      var regWrMask = BigInt(0)

      // gw_cmd0: 8-entry in-order FIFO + enqueue-time bank/row trackers
      val cmdFifo = mutable.Queue.empty[CmdEntry]
      var bankInTmp = 0
      val rowInTmp = Array.fill(8)(0)
      var cmdFullReg = false

      // gw_wr_data0/wr_fifo: 16-entry write data FIFO + registered Almost_Full -> wr_data_rdy
      val wrFifo = mutable.Queue.empty[WriteEntry]
      var wrAlmostFullReg = false
      var wrRdyReg = true

      // gwmc_bank_ctrl FSM & state
      var state: FsmState = FsmState.IDLE
      var preInfoValid = false
      var preCmd: CmdEntry = null
      val bankActed = Array.fill(8)(false)

      // Timing counters (100 MHz ddr_clk)
      var tRcdCnt = 0
      var tRpCnt = 0
      var tRasCnt = 0
      var tRtpCnt = 0
      var tRtwCnt = 0
      var tWtpCnt = 0
      var tWtrCnt = 0
      var tRfcCnt = 0
      val actShiftReg = Array.fill(cfg.tFawWindow)(false)
      var tFawCnt = 0

      // gwmc_timing_ctrl refresh timer
      var refTimer = cfg.tRefiCycles
      var refReq = false

      // PHY read return delay pipe
      val pendingReads = mutable.Queue.empty[PendingRead]

      def cmdReadyNow(): Boolean = {
        val base = calibDone && !cmdFullReg
        if (!base) false
        else if (cfg.randomBackpressureProb > 0.0) rng.nextDouble() >= cfg.randomBackpressureProb
        else true
      }

      def wrReadyNow(): Boolean = {
        val base = calibDone && wrRdyReg
        if (!base) false
        else if (cfg.randomBackpressureProb > 0.0) rng.nextDouble() >= cfg.randomBackpressureProb
        else true
      }

      while (true) {
        val curCmdReady = cmdReadyNow()
        val curWrReady = wrReadyNow()
        app.calibDone #= calibDone
        app.cmd.ready #= curCmdReady
        app.write.ready #= curWrReady

        // Drive rd_data_valid / rd_data from PHY return queue
        if (pendingReads.nonEmpty && pendingReads.head.readyCycle <= cycle) {
          val rd = pendingReads.dequeue()
          app.read.valid #= true
          app.read.fragment #= rd.data
          app.read.last #= true
        } else {
          app.read.valid #= false
        }

        cd.waitSampling()
        cycle += 1
        handle.totalDdrCycles = cycle

        // Sample DUT inputs
        val cmdValid = app.cmd.valid.toBoolean
        val cmdOpcode = app.cmd.opcode.toInt
        val cmdAddr = app.cmd.address.toLong
        val wrValid = app.write.valid.toBoolean
        val wrData = app.write.fragment.data.toBigInt
        val wrMask = app.write.fragment.mask.toBigInt
        val wrEnd = app.write.last.toBoolean

        // --- Built-in Gowin Native App Protocol Assertions ---
        if (!calibDone) {
          assert(!cmdValid, s"[cycle $cycle] GowinDdr3App protocol error: cmd_en asserted before init_calib_complete")
          assert(!wrValid, s"[cycle $cycle] GowinDdr3App protocol error: wr_data_en asserted before init_calib_complete")
        }
        if (wrValid) {
          assert(wrEnd, s"[cycle $cycle] GowinDdr3App protocol error: wr_data_en=1 with wr_data_end=0 (Gowin drops write data)")
        }
        if (prevCmdStalled) {
          assert(
            cmdValid && cmdOpcode == prevCmdOpcode && cmdAddr == prevCmdAddr,
            s"[cycle $cycle] GowinDdr3App protocol error: cmd channel mutated while cmd_ready=0"
          )
        }
        if (prevWrStalled) {
          assert(
            wrValid && wrData == prevWrData && wrMask == prevWrMask && wrEnd == prevWrEnd,
            s"[cycle $cycle] GowinDdr3App protocol error: write channel mutated while wr_data_rdy=0"
          )
        }

        val cmdFire = cmdValid && curCmdReady
        val wrFire = wrValid && curWrReady

        prevCmdStalled = cmdValid && !curCmdReady
        if (prevCmdStalled) {
          prevCmdOpcode = cmdOpcode
          prevCmdAddr = cmdAddr
        }
        prevWrStalled = wrValid && !curWrReady
        if (prevWrStalled) {
          prevWrData = wrData
          prevWrMask = wrMask
          prevWrEnd = wrEnd
        }

        if (cmdFire) {
          assert(
            cmdOpcode == 0 || cmdOpcode == 1,
            s"[cycle $cycle] GowinDdr3App protocol error: illegal opcode=$cmdOpcode (expected 0=WRITE or 1=READ)"
          )
          assert(
            (cmdAddr & 7L) == 0L,
            s"[cycle $cycle] GowinDdr3App protocol error: BL8 addr=0x${cmdAddr.toHexString} not aligned to 8 words"
          )
        }

        // Calibration ramp-up
        if (!calibDone) {
          if (cycle >= cfg.calibCycles) {
            calibDone = true
          }
        } else {
          // 1. Periodic refresh timer (gwmc_timing_ctrl)
          if (cfg.enableRefresh) {
            if (refTimer > 1) {
              refTimer -= 1
            } else {
              refTimer = cfg.tRefiCycles
              refReq = true
            }
          }

          // 2. Capture registered frontend into gw_cmd0 & wr_fifo (matches 1-cycle app_en / wr_wrbuf reg)
          if (regAppEn) {
            assert(
              cmdFifo.size < cfg.cmdQueueDepth,
              s"[cycle $cycle] GowinDdr3SimModel internal error: gw_cmd0 overflow (size=${cmdFifo.size})"
            )
            val bank = ((regAppAddr >> 25) & 0x7L).toInt
            val row = ((regAppAddr >> 10) & 0x7fffL).toInt
            val col = (regAppAddr & 0x3ffL).toInt
            val byteAddr = (regAppAddr >> 3) << 5 // wordIdx * 32 bytes
            val bChg = bank != bankInTmp
            val rChg = row != rowInTmp(bank)
            bankInTmp = bank
            rowInTmp(bank) = row
            cmdFifo.enqueue(CmdEntry(regAppIsWrite, bank, row, col, byteAddr, rChg, bChg))
          }
          if (regWrEn) {
            assert(
              wrFifo.size < cfg.wrQueueDepth,
              s"[cycle $cycle] GowinDdr3SimModel internal error: wr_fifo overflow (size=${wrFifo.size})"
            )
            wrFifo.enqueue(WriteEntry(regWrData, regWrMask))
          }

          // Register new handshake for next cycle
          regAppEn = cmdFire
          regAppIsWrite = cmdOpcode == 0
          regAppAddr = cmdAddr
          regWrEn = wrFire
          regWrData = wrData
          regWrMask = wrMask

          // 3. gwmc_bank_ctrl FSM execution (matches gate-level .vo transitions 1:1)
          var sendRd = false
          var sendWr = false
          var sendAct = false
          var sendPre = false
          var sendRef = false
          var nextState: FsmState = state
          var popCmd = false

          def dec(v: Int): Int = if (v > 0) v - 1 else 0

          // Evaluate outgoing actions & transitions based on current state
          state match {
            case FsmState.IDLE =>
              for (b <- 0 until 8) bankActed(b) = false
              if (refReq) {
                nextState = FsmState.REF
                refReq = false
              } else if (preInfoValid) {
                nextState = if (preCmd.isWrite) FsmState.ACT_WR else FsmState.ACT_RD
              } else if (cmdFifo.nonEmpty) {
                nextState = if (cmdFifo.head.isWrite) FsmState.WRITE else FsmState.READ
              }

            case FsmState.ACT_RD =>
              if (tRpCnt == 0 && tRfcCnt == 0 && tFawCnt < 4) {
                sendAct = true
                bankActed(preCmd.bank) = true
                handle.actCount += 1
                nextState = FsmState.ACT2RD
              }

            case FsmState.ACT2RD =>
              if (tRcdCnt == 0) {
                nextState = FsmState.READ
              }

            case FsmState.ACT_WR =>
              if (tRpCnt == 0 && tRfcCnt == 0 && tFawCnt < 4) {
                sendAct = true
                bankActed(preCmd.bank) = true
                handle.actCount += 1
                nextState = FsmState.ACT2WR
              }

            case FsmState.ACT2WR =>
              if (tRcdCnt == 0) {
                nextState = FsmState.WRITE
              }

            case FsmState.READ =>
              if (preInfoValid) {
                sendRd = true
              }
              if (refReq) {
                refReq = false
                if (cmdFifo.nonEmpty) {
                  popCmd = true
                } else {
                  preInfoValid = false
                }
                nextState = FsmState.RP2REF
              } else if (cmdFifo.nonEmpty) {
                val nxt = cmdFifo.head
                popCmd = true
                val bActed = bankActed(nxt.bank)
                val isRowHit = bActed && !nxt.rowChange && (!cfg.strictBankChangePrecharge || !nxt.bankChange)
                val needPre = (cfg.strictBankChangePrecharge && nxt.bankChange) || (nxt.rowChange && bActed)
                if (isRowHit) {
                  handle.rowHitCount += 1
                  nextState = if (nxt.isWrite) FsmState.R2W else FsmState.READ
                } else if (needPre) {
                  if (nxt.bankChange) handle.bankChangeCount += 1 else handle.rowConflictCount += 1
                  nextState = if (nxt.isWrite) FsmState.RP2AW else FsmState.RP2AR
                } else {
                  nextState = if (nxt.isWrite) FsmState.ACT_WR else FsmState.ACT_RD
                }
              } else {
                // Stay in READ (infinite open-page idle until next command or refresh)
                preInfoValid = false
              }

            case FsmState.WRITE =>
              if (preInfoValid) {
                sendWr = true
              }
              if (refReq) {
                refReq = false
                if (cmdFifo.nonEmpty) {
                  popCmd = true
                } else {
                  preInfoValid = false
                }
                nextState = FsmState.WP2REF
              } else if (cmdFifo.nonEmpty) {
                val nxt = cmdFifo.head
                popCmd = true
                val bActed = bankActed(nxt.bank)
                val isRowHit = bActed && !nxt.rowChange && (!cfg.strictBankChangePrecharge || !nxt.bankChange)
                val needPre = (cfg.strictBankChangePrecharge && nxt.bankChange) || (nxt.rowChange && bActed)
                if (isRowHit) {
                  handle.rowHitCount += 1
                  nextState = if (nxt.isWrite) FsmState.WRITE else FsmState.W2R
                } else if (needPre) {
                  if (nxt.bankChange) handle.bankChangeCount += 1 else handle.rowConflictCount += 1
                  nextState = if (nxt.isWrite) FsmState.WP2AW else FsmState.WP2AR
                } else {
                  nextState = if (nxt.isWrite) FsmState.ACT_WR else FsmState.ACT_RD
                }
              } else {
                // Stay in WRITE (infinite open-page idle)
                preInfoValid = false
              }

            case FsmState.R2W =>
              if (tRtwCnt == 0) nextState = FsmState.WRITE

            case FsmState.W2R =>
              if (tWtrCnt == 0) nextState = FsmState.READ

            case FsmState.RP2AR =>
              if (tRtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.ACT_RD
              }

            case FsmState.RP2AW =>
              if (tRtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.ACT_WR
              }

            case FsmState.WP2AR =>
              if (tWtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.ACT_RD
              }

            case FsmState.WP2AW =>
              if (tWtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.ACT_WR
              }

            case FsmState.RP2REF =>
              if (tRtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.REF
              }

            case FsmState.WP2REF =>
              if (tWtpCnt == 0 && tRasCnt == 0) {
                sendPre = true
                handle.preCount += 1
                nextState = FsmState.REF
              }

            case FsmState.REF =>
              if (tRpCnt == 0 && tRfcCnt == 0 && tFawCnt < 4) {
                sendRef = true
                handle.refCount += 1
                for (b <- 0 until 8) bankActed(b) = false
                nextState = FsmState.IDLE
              }
          }

          // Execute backing memory read/write on sendRd / sendWr
          if (sendRd) {
            handle.readCmdCount += 1
            val data = readBurst(preCmd.byteAddr, burstBytes)
            pendingReads.enqueue(PendingRead(cycle + cfg.phyReadLatency, data))
          }
          if (sendWr) {
            handle.writeCmdCount += 1
            assert(
              wrFifo.nonEmpty,
              s"[cycle $cycle] GowinDdr3App protocol error: write cmd executed (addr=0x${preCmd.byteAddr.toHexString}) with empty wr_fifo"
            )
            val wr = wrFifo.dequeue()
            // Gowin wr_data_mask is active-high mask (1 = masked), invert for active-high byte enable
            val byteEnable = (~wr.gowinMask) & fullByteMask
            writeBurst(preCmd.byteAddr, burstBytes, wr.data, byteEnable)
          }

          // Pop next command into preCmd if requested
          if (popCmd) {
            preCmd = cmdFifo.dequeue()
            preInfoValid = true
          }

          // Update timing counters (reload on DRAM command fire, decrement otherwise)
          tRcdCnt = if (sendAct) cfg.tRcdLoad else dec(tRcdCnt)
          tRpCnt = if (sendPre) cfg.tRpLoad else dec(tRpCnt)
          tRasCnt = if (sendAct) cfg.tRasLoad else dec(tRasCnt)
          tRtpCnt = if (sendRd) cfg.tRtpLoad else dec(tRtpCnt)
          tRtwCnt = if (sendRd) cfg.tRtwLoad else dec(tRtwCnt)
          tWtpCnt = if (sendWr) cfg.tWtpLoad else dec(tWtpCnt)
          tWtrCnt = if (sendWr) cfg.tWtrLoad else dec(tWtrCnt)
          tRfcCnt = if (sendRef) cfg.tRfcLoad else dec(tRfcCnt)

          // tFAW sliding window
          val retiringAct = actShiftReg(cfg.tFawWindow - 1)
          for (i <- (cfg.tFawWindow - 1) to 1 by -1) {
            actShiftReg(i) = actShiftReg(i - 1)
          }
          actShiftReg(0) = sendAct
          tFawCnt = tFawCnt + (if (sendAct) 1 else 0) - (if (retiringAct) 1 else 0)

          state = nextState

          // 4. Update FIFO full / ready flags (matches gw_cmd0 occupancy >= 5 & wr_fifo Almost_Full >= 14 + 1-cycle reg)
          cmdFullReg = cmdFifo.size >= cfg.cmdFullThreshold
          wrRdyReg = !wrAlmostFullReg
          wrAlmostFullReg = wrFifo.size >= cfg.wrAlmostFullThreshold
        }
      }
    }

    handle
  }
}
