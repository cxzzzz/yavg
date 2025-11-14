package yavg.rtl.core.fetch

import spinal.core._
import spinal.lib._
import yavg.GlobalParam

/*case class MemBusTagBundle(uuidWidth:Int,
                             warpNum:Int
                    ) extends Bundle{
  val uuid = UInt(uuidWidth bits)
  val warpId = UInt(log2Up(warpNum) bits)
}*/

case class MemBusIf[FT<: Data, TT<: Data](dataWidth:Int,
                    addrWidth:Int, flagsGen:FT,
                    tagGen:TT
              ) extends Bundle with IMasterSlave {

  case class MemBusReqIfPayload() extends Bundle{
    assert(dataWidth % 8 == 0)
    val write = Bool()
    val addr = UInt(addrWidth bits)
    val data = Bits(dataWidth bits)
    val strb = Bits(dataWidth/8 bits)
    val flags = cloneOf(flagsGen)
    val tag = cloneOf(tagGen)
  }

  case class MemBusRspIfPayload() extends Bundle{
    val data = Bits(dataWidth bits)
    val tag = cloneOf(tagGen)
  }

  val req = Stream(MemBusReqIfPayload())
  val rsp = Stream(MemBusRspIfPayload())

  override def asMaster(): Unit = {
    master(req)
    slave(rsp)
  }
}

case class FetchIfPayload(gp:GlobalParam) extends Bundle{
  val uuid = UInt(gp.uuidWidth bits)
  val wid = UInt(log2Up(gp.warpNum) bits)
  val tmask = Bits(gp.threadNumPerWarp bits)
  val pc = UInt(gp.pcWidth bits)
  val instr = Bits(gp.instrWidth bits)
}

case class FetchIf(gp:GlobalParam) extends Stream(FetchIfPayload(gp))

trait FetchService {
  def getICacheIf: MemBusIf[FetchMemFlags, FetchMemTag]
}
