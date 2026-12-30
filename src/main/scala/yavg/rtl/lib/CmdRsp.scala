package yavg.rtl.lib

import spinal.core._
import spinal.lib._

/** Paired command/response interface supporting any `IMasterSlave` channel combination
  * (e.g. `Stream`/`Stream`, `Stream`/`Flow`, `Flow`/`Flow`).
  */
class CmdRsp[C <: Data with IMasterSlave, R <: Data with IMasterSlave](
    val cmdType: HardType[C],
    val rspType: HardType[R]
) extends Bundle with IMasterSlave {
  val cmd = cmdType()
  val rsp = rspType()

  override def asMaster(): Unit = {
    master(cmd)
    slave(rsp)
  }

  override def clone: CmdRsp[C, R] = new CmdRsp(cmdType, rspType)
}

object CmdRsp {
  def apply[C <: Data with IMasterSlave, R <: Data with IMasterSlave](
      cmdGen: => C,
      rspGen: => R
  ): CmdRsp[C, R] = new CmdRsp(HardType(cmdGen), HardType(rspGen))
}
