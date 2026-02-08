package yavg.rtl.mem

import spinal.core._
import spinal.lib.{Flow, Stream, StreamArbiter, StreamArbiterFactory, StreamDemux, StreamFifo, StreamMux, master, slave}
import spinal.lib.bus.simple.PipelinedMemoryBus
import yavg.rtl.lib.mem.CoreMemBus


/*
class SimpleInstrMem[FT<:Data, TT<:Data](instrWidth:Int, depth:Int, coreBusGen: => MemBusIf[FT, TT]) extends Component {

  val io = new Bundle{
    val core = slave(coreBusGen)
    val bus = slave(PipelinedMemoryBus(log2Up(depth), instrWidth))
  }

  val busWr, busRd = cloneOf(io.bus.cmd)
  val busMux = StreamMux(io.bus.cmd.write.asUInt, Array(busRd, busWr))

  val reqs = Seq.fill(2){Stream(new Bundle {
    val data = Bits(instrWidth bits)
    val addr = UInt(log2Up(depth) bits)
    val write = Bool()
    val tag = cloneOf(io.core.req.tag)
    val sel = UInt(1 bits)
  })}

  reqs(0).translateFrom(io.bus.cmd){
    (dst, src) => {
      dst.data := src.data
      dst.addr := src.address
      dst.write := src.write
      dst.tag.assignDontCare()
      dst.sel := 0
    }
  }

  reqs(1).translateFrom(io.core.req){
    (dst, src) => {
      dst.data := src.data
      dst.addr := src.addr
      dst.write := src.write
      dst.tag := src.tag
      dst.sel := 1
    }
  }


  val req = StreamArbiterFactory().lowerFirst.on(reqs)

  val mem = new StreamSinglePortMem(instrWidth, depth, withMask = false, tagType = new Bundle{
    val tag = cloneOf(io.core.req.tag)
    val sel = UInt(1 bits)
    val write = Bool()
  }, withWriteRsp= false)

  mem.io.in.translateFrom(req){
    (dst, src) => {
      dst.cmd.data := src.data
      dst.cmd.write := src.write
      dst.cmd.address := src.addr
      dst.cmd.mask.assignDontCare()
      dst.tag.tag := src.tag
      dst.tag.sel := src.sel
      dst.tag.write := src.write
    }
  }

  val rsps = StreamDemux(mem.io.out, mem.io.out.tag.sel, 2)

  io.bus.rsp.translateFrom(rsps(0).throwWhen(rsps(0).tag.write).asFlow){
    (dst, src) => {
      dst.data := src.rsp.data
    }
  }

  io.core.rsp.translateFrom(rsps(1).throwWhen(rsps(1).tag.write)){
    (dst, src) => {
      dst.data := src.rsp.data
      dst.tag := src.tag.tag
    }
  }
}
 */
