package yavg.rtl.mem

import spinal.core._
import spinal.lib.{StreamArbiterFactory, StreamDemux, slave, Stream}
import yavg.rtl.lib.mem.CoreMemBus


/*
class SharedMem[FT<:Data, TT<:Data](dataWidth:Int, depth:Int, portNum:Int, coreBusGen: => MemBusIf[FT, TT], bankNum:Int) extends Component {
  assert(dataWidth % 8 == 0)
  val io = new Bundle {
    val core = Vec.fill(portNum)(slave(coreBusGen))
  }

  assert(depth % bankNum == 0)


  class BankReqBundle extends Bundle {
    val cmd = cloneOf(io.core(0).req.payloadType)
    val portIdx = UInt(log2Up(portNum) bits)
  }
  val coreReqs = for(i <- 0 until portNum) yield {
    new Area {
      val req = io.core(i).req.queue(2, latency = 1)
      val sel = coreReqs(i).addr( log2Up(bankNum * dataWidth/8) downto log2Up(dataWidth/8))
      val demuxReqs = StreamDemux(req, sel, bankNum)
      val bankReqs = Vec.fill(bankNum)(new Stream(new BankReqBundle))

      for(i <- 0 until bankNum) {
        bankReqs(i).translateFrom(demuxReqs(i)){
          (dst, src) => {
            dst.cmd := src
            dst.portIdx := i
          }
        }
      }
    }
  }

  class MemTag extends Bundle {
    val tag = cloneOf(io.core(0).req.tag)
    val portIdx = UInt(log2Up(portNum) bits)
  }


  val bankReqs = for(i <- 0 until bankNum) yield {new Area{

    val reqs =
      coreReqs.map(_.bankReqs(i))
    val req = StreamArbiterFactory().roundRobin.transactionLock.on(reqs).stage()
    val mem = new StreamSinglePortMem(dataWidth, depth / bankNum, new MemTag, withMask = true, withWriteRsp = true)

    val addrInBank = req.cmd.addr(req.cmd.addr.getWidth - 1 downto log2Up(bankNum * dataWidth/8))
    mem.io.in.translateFrom(req){(dst, src)=>{
      dst.cmd.address := addrInBank
      dst.cmd.write := src.cmd.write
      dst.cmd.mask := src.cmd.strb
      dst.cmd.data := src.cmd.data
      dst.tag.tag := src.cmd.tag
      dst.tag.portIdx := src.portIdx
    }}

    val rsp = mem.io.out

    val rsps = StreamDemux(rsp, rsp.tag.portIdx, portNum)
  }}

  val coreRsps = for(i <- 0 until portNum) yield {
    new Area {
      val bankRsps = bankReqs.map(_.rsps(i))
      val rsp = StreamArbiterFactory().roundRobin.on(bankRsps).stage()

      io.core(i).rsp.translateFrom(rsp){
        (dst, src) => {
          dst.data := src.rsp.data
          dst.tag := src.tag.tag
        }
      }
    }
  }
}*/
