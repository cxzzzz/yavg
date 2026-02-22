package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi.{Axi4Config, Axi4Shared}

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

  def toAxi4Shared(withWriteRsp:Boolean = false): Axi4Shared = {
    val axiConfig = Axi4Config(
      dataWidth = config.dataWidth,
      addressWidth = config.addrWidth,
      idWidth = config.tagGen.getBitsWidth,
      useLen = false,
      useSize = true,
      useBurst = false,
    )
    val axiBus = new Axi4Shared(axiConfig)

    val (arw, w) = StreamFork2(req, synchronous = false)

    axiBus.arw.translateFrom(arw){
      (dst, src)=>{
        dst.write := src.write
        dst.addr := src.address
        dst.id := src.tag.asBits.asUInt
        dst.size := log2Up(config.dataWidth/8)
      }
    }
    axiBus.w.translateFrom(w.throwWhen(!w.write)){
      (dst, src)=>{
        dst.data := src.data
        dst.strb := src.mask
        dst.last := True
      }
    }

    val rrsp = CoreMemBusRsp(config)

    rrsp.translateFrom(axiBus.r){
      (dst, src)=>{
        dst.data := src.data
        dst.tag.assignFromBits(src.id.asBits)
      }
    }

    if(withWriteRsp) {
      val wrsp = CoreMemBusRsp(config)
      wrsp.translateFrom(axiBus.b) {
        (dst, src) => {
          dst.data.assignDontCare()
          dst.tag.assignFromBits(src.id.asBits)
        }
      }
      val rspArbiter = StreamArbiterFactory.roundRobin.buildOn(rrsp, wrsp)
      rsp << rspArbiter.io.output
    } else {
      axiBus.b.freeRun()
      rsp << rrsp
    }

    axiBus
  }
}
