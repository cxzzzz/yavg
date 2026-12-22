package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.fsm._

/** Split-transaction configuration port: master pushes updates over `cmd`,
  * slave confirms commitment via `rsp`.
  */
case class CfgPort[T <: Data](dataType: HardType[T]) extends Bundle with IMasterSlave {
  val cmd = Stream(dataType())
  val rsp = Flow(NoData())

  override def asMaster(): Unit = {
    master(cmd)
    slave(rsp)
  }
}

object CfgPort {
  /** Broadcasts one master `CfgPort` to multiple slaves, waiting for all slaves to acknowledge. */
  def broadcast[T <: Data](src: CfgPort[T], dsts: Seq[CfgPort[T]]): Unit = new Composite(src, "broadcast") {
    require(dsts.nonEmpty, "CfgPort.broadcast requires at least one slave")
    if (dsts.size == 1) {
      src <> dsts.head
    } else {
      val forked = StreamFork(src.cmd, dsts.size, synchronous = true)
      dsts.zip(forked).foreach { case (dst, f) => dst.cmd << f }

      val rspSeen = Vec.fill(dsts.size)(RegInit(False))
      val allRsp = Vec.tabulate(dsts.size)(i => rspSeen(i) || dsts(i).rsp.valid).asBits.andR
      for (i <- dsts.indices) {
        when(allRsp) {
          rspSeen(i) := False
        } elsewhen (dsts(i).rsp.valid) {
          rspSeen(i) := True
        }
      }
      src.rsp.valid := allRsp
    }
  }
}

object BmbSocketCtrl {
  val addressWidth: Int = 5
  val byteSize: BigInt = BigInt(1) << addressWidth
  val localMemStrideLog2Offset: Int = 0x00

  def busCapabilities(dataWidth: Int = 32): BmbAccessCapabilities =
    BmbAccessCapabilities(
      addressWidth = addressWidth,
      dataWidth = dataWidth,
      lengthWidthMax = log2Up(dataWidth / 8),
      alignment = BmbParameter.BurstAlignement.WORD,
      canRead = true,
      canWrite = true,
      canMask = false
    )
}

/** Per-socket MMIO controller mapping `LOCAL_MEM_STRIDE_LOG2` onto a split-transaction `CfgPort`.
  *
  * Holds BMB write completion until the target confirms commit on `io.cfg.rsp`.
  */
class BmbSocketCtrl(
    val p: BmbParameter,
    val defaultStrideLog2: Int,
    val strideLog2Width: Int
) extends Component {
  val io = new Bundle {
    val bus = slave(Bmb(p))
    val cfg = master(CfgPort(UInt(strideLog2Width bits)))
  }

  val strideReg = RegInit(U(defaultStrideLog2, strideLog2Width bits))
  val rspStream = Stream(Fragment(BmbRsp(p)))
  io.bus.rsp << rspStream.m2sPipe()

  val isStrideAddr = io.bus.cmd.address === BmbSocketCtrl.localMemStrideLog2Offset
  val isStrideWrite = io.bus.cmd.valid && io.bus.cmd.isWrite && isStrideAddr

  io.bus.cmd.ready := False
  io.cfg.cmd.setIdle()
  rspStream.setIdle()

  private def driveRspFromCmd(): Unit = {
    rspStream.valid := io.bus.cmd.valid
    rspStream.last := True
    rspStream.source := io.bus.cmd.source
    rspStream.context := io.bus.cmd.context
    rspStream.setSuccess()
    rspStream.data := strideReg.resize(p.access.dataWidth).andMask(isStrideAddr).asBits
    io.bus.cmd.ready := rspStream.ready
  }

  val fsm = new StateMachine {
    val idle: State = makeInstantEntry()
    val waitRsp: State = new State
    val commit: State = new State

    idle.whenIsActive {
      when(isStrideWrite) {
        io.cfg.cmd.valid := True
        io.cfg.cmd.payload := io.bus.cmd.data.asUInt.resized
        when(io.cfg.cmd.ready) {
          when(io.cfg.rsp.valid) {
            goto(commit)
          } otherwise {
            goto(waitRsp)
          }
        }
      } otherwise {
        driveRspFromCmd()
      }
    }

    waitRsp.whenIsActive {
      when(io.cfg.rsp.valid) {
        goto(commit)
      }
    }

    commit.whenIsActive {
      driveRspFromCmd()
      when(io.bus.cmd.fire) {
        strideReg := io.bus.cmd.data.asUInt.resized
        goto(idle)
      }
    }
  }
}
