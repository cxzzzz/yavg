package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._

case class SimdBusParameter(
    addressWidth: Int,
    dataWidth: Int,
    laneCount: Int,
    sourceWidth: Int,
    contextWidth: Int = 0
) {
  require(addressWidth >= 1 && dataWidth >= 8 && isPow2(dataWidth))
  require(laneCount >= 1 && sourceWidth >= 0 && contextWidth >= 0)

  val byteCount: Int = dataWidth / 8
  val wordAlignShift: Int = log2Up(byteCount)
  val sourceCount: Int = 1 << sourceWidth
}

case class SimdBusCmd(p: SimdBusParameter) extends Bundle {
  val source = UInt(p.sourceWidth bits)
  val context = Bits(p.contextWidth bits)
  val isWrite = Bool()
  val laneMask = Bits(p.laneCount bits)
  val address = Vec.fill(p.laneCount)(UInt(p.addressWidth bits))
  val data = Vec.fill(p.laneCount)(Bits(p.dataWidth bits))
  val mask = Vec.fill(p.laneCount)(Bits(p.byteCount bits))
}

case class SimdBusRsp(p: SimdBusParameter) extends Bundle {
  val source = UInt(p.sourceWidth bits)
  val context = Bits(p.contextWidth bits)
  val laneMask = Bits(p.laneCount bits)
  val data = Vec.fill(p.laneCount)(Bits(p.dataWidth bits))
}

/** Single-handshake SIMD scatter/gather memory bus supporting partial-lane responses.
  *
  * Protocol contract:
  * - Each `cmd` carries `laneMask` (non-zero); downstream may split execution and return
  *   multiple disjoint `rsp` beats whose `laneMask` union equals the original `cmd.laneMask`.
  * - Transactions with the same `source` targeting the same address space execute in order.
  */
case class SimdBus(p: SimdBusParameter) extends Bundle with IMasterSlave {
  val cmd = Stream(SimdBusCmd(p))
  val rsp = Stream(SimdBusRsp(p))

  override def asMaster(): Unit = {
    master(cmd)
    slave(rsp)
  }

  def <<(that: SimdBus): Unit = {
    this.cmd << that.cmd
    that.rsp << this.rsp
  }

  def >>(that: SimdBus): Unit = that << this

  def pipelined(
      cmdValid: Boolean = false,
      cmdReady: Boolean = false,
      rspValid: Boolean = false,
      rspReady: Boolean = false
  ): SimdBus = {
    val ret = SimdBus(p)
    ret.cmd << this.cmd.pipelined(m2s = cmdValid, s2m = cmdReady)
    this.rsp << ret.rsp.pipelined(m2s = rspValid, s2m = rspReady)
    ret
  }
}
