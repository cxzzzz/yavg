package yavg.rtl.lib.bus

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
  Stream(CoreMemBusReqPayload(config)) {
  def connectFrom[SFT<:Data, STT<:Data](that: CoreMemBusReq[SFT, STT],
                                        tagAssignment: (TT, STT) => Unit = (dst:TT, src:STT) => dst.assignFrom(src),
                                        flagsAssignment: (FT, SFT) => Unit = (dst:FT, src:SFT) => dst.assignFrom(src)): Unit = {
    this.translateFrom(that){(dst, src)=>{
      dst.data := src.data
      dst.mask := src.mask
      dst.address := src.address
      dst.write := src.write
      flagsAssignment(dst.flags, src.flags)
      tagAssignment(dst.tag, src.tag)
    }}
  }
}

case class CoreMemBusRsp[FT<: Data, TT<: Data](config: CoreMemBusConfig[FT, TT]) extends
  Stream(CoreMemBusRspPayload(config)) {
  def connectFrom[SFT<:Data, STT<:Data](that: CoreMemBusRsp[SFT, STT],
                                        tagAssignment: (TT, STT) => Unit = (dst:TT, src:STT) => dst.assignFrom(src)): Unit = {
    this.translateFrom(that){(dst, src)=>{
      dst.data := src.data
      tagAssignment(dst.tag, src.tag)
    }}
  }
}

case class CoreMemBus[FT<: Data, TT<: Data](config:CoreMemBusConfig[FT, TT]
              ) extends Bundle with IMasterSlave {


  val req = CoreMemBusReq(config)
  val rsp = CoreMemBusRsp(config)

  override def asMaster(): Unit = {
    master(req)
    slave(rsp)
  }

  def removeFlags:CoreMemBus[NoData, TT] = {
    val newConfig = config.copy(flagsGen = NoData)
    val newBus = new CoreMemBus(newConfig)
    newBus.req.connectFrom(req,
      flagsAssignment = (dst:NoData, src:FT) => dst := NoData
    )
    rsp.connectFrom[NoData, TT](newBus.rsp)
    newBus
  }

  def castTagToBits(tagWidth:Int = -1):CoreMemBus[FT, Bits] = {
    val bitTagWidth = if(tagWidth >=0) tagWidth else config.tagGen.getBitsWidth
    assert(bitTagWidth >= config.tagGen.getBitsWidth, s"tagWidth($bitTagWidth) must be greater than or equal to tagGen.getBitsWidth(${config.tagGen.getBitsWidth})")

    val newConfig = config.copy(tagGen = Bits(bitTagWidth bits))  
    val newBus = new CoreMemBus(newConfig)
    newBus.req.connectFrom(req,
      tagAssignment = (dst:Bits, src:TT) => dst := src.asBits.resize(bitTagWidth)
    )
    rsp.connectFrom[FT, Bits](newBus.rsp,
      tagAssignment = (dst:TT, src:Bits) => dst := src.resize(config.tagGen.getBitsWidth).as(config.tagGen)
    )
    newBus
  }

  def resizeAddr(addrWidth:Int):CoreMemBus[FT, TT] = {
    val newConfig = config.copy(addrWidth = addrWidth)
    val newBus = new CoreMemBus(newConfig)
    newBus.req.translateFrom(req){(dst, src)=>{
      dst.data := src.data
      dst.address := src.address.resize(addrWidth)
      dst.mask := src.mask
      dst.flags := src.flags
      dst.tag := src.tag
      dst.write := src.write
    }}
    rsp << newBus.rsp
    newBus
  }

  def <<(that: CoreMemBus[FT, TT]): Unit = {
    req << that.req
    rsp >> that.rsp
  }

  def >>(that: CoreMemBus[FT, TT]): Unit = {
    req >> that.req
    rsp << that.rsp
  }
}
