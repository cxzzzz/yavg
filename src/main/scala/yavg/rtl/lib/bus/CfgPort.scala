package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._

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
