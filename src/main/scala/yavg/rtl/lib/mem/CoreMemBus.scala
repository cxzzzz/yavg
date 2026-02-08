package yavg.rtl.lib.mem

import spinal.core._
import spinal.lib._

case class CoreMemBusConfig[FT<: Data, TT<: Data](dataWidth:Int,
                                                  addrWidth:Int, flagsGen:FT,
                                                  tagGen:TT, withWriteRsp:Boolean = false
              )

case class CoreMemBusReqPayload[FT<:Data, TT<:Data](config: CoreMemBusConfig[FT, TT]) extends Bundle{
  import config._
  assert(dataWidth % 8 == 0)
  val write = Bool()
  val address = UInt(addrWidth bits)
  val data = Bits(dataWidth bits)
  val mask = Bits(dataWidth/8 bits)
  val flags = cloneOf(flagsGen)
  val tag = cloneOf(tagGen)
}

case class CoreMemBusRspPayload[FT<:Data, TT<:Data](config: CoreMemBusConfig[FT, TT]) extends Bundle{
  import config._
  val data = Bits(dataWidth bits)
  val tag = cloneOf(tagGen)
}

case class CoreMemBusReq[FT<: Data, TT<: Data](config: CoreMemBusConfig[FT, TT]) extends
  Stream(CoreMemBusReqPayload(config))

case class CoreMemBusRsp[FT<: Data, TT<: Data](config: CoreMemBusConfig[FT, TT]) extends
  Stream(CoreMemBusRspPayload(config))

case class CoreMemBus[FT<: Data, TT<: Data](config:CoreMemBusConfig[FT, TT]
              ) extends Bundle with IMasterSlave {


  val req = CoreMemBusReq(config)
  val rsp = CoreMemBusRsp(config)

  override def asMaster(): Unit = {
    master(req)
    slave(rsp)
  }
}
