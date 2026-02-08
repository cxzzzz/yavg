package yavg.rtl.lib

import spinal.core._
import spinal.lib._

case class MemBusConfig[FT<: Data, TT<: Data](dataWidth:Int,
                                        addrWidth:Int, flagsGen:FT,
                                        tagGen:TT
              )

case class MemBusReqPayload[FT<:Data, TT<:Data](config: MemBusConfig[FT, TT]) extends Bundle{
  import config._
  assert(dataWidth % 8 == 0)
  val write = Bool()
  val addr = UInt(addrWidth bits)
  val data = Bits(dataWidth bits)
  val strb = Bits(dataWidth/8 bits)
  val flags = cloneOf(flagsGen)
  val tag = cloneOf(tagGen)
}

case class MemBusRspPayload[FT<:Data, TT<:Data](config: MemBusConfig[FT, TT]) extends Bundle{
  import config._
  val data = Bits(dataWidth bits)
  val tag = cloneOf(tagGen)
}

case class MemBusReq[FT<: Data, TT<: Data](config: MemBusConfig[FT, TT]) extends
  Stream(MemBusReqPayload(config))

case class MemBusRsp[FT<: Data, TT<: Data](config: MemBusConfig[FT, TT]) extends
  Stream(MemBusRspPayload(config))

case class MemBus[FT<: Data, TT<: Data]( config:MemBusConfig[FT, TT]
              ) extends Bundle with IMasterSlave {
  import config._


  val req = MemBusReq(config)
  val rsp = MemBusRsp(config)

  override def asMaster(): Unit = {
    master(req)
    slave(rsp)
  }
}
