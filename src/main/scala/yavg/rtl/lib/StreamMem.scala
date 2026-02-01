package yavg.rtl.lib

import spinal.core._
import spinal.lib.{Stream, StreamDemux, master, slave}
import spinal.lib.bus.simple.{PipelinedMemoryBus, PipelinedMemoryBusCmd, PipelinedMemoryBusConfig, PipelinedMemoryBusRsp}
import spinal.lib.Flow
import spinal.lib.StreamFifo


/*
class StreamMem[T <: Data](dataWidth:Int, depth:Int, tagType: T, withMask:Boolean = true, withWriteRsp:Boolean = false) {
    val cfg = PipelinedMemoryBusConfig(log2Up(depth), dataWidth)
    val io = new Bundle{
        val in= slave(Stream(new Bundle{
            val cmd = PipelinedMemoryBusCmd(cfg)
            val tag = cloneOf(tagType)
        }))
        val out= master(Stream(new Bundle{
            val rsp = PipelinedMemoryBusRsp(cfg)
            val tag = cloneOf(tagType)
        }))
    }

    val mem = new Mem(Bits(dataWidth bits), depth)

    val req = io.in.continueWhen((Bool(!withWriteRsp) && io.in.cmd.write) || (2 - rsp.valid.asUInt >= rspFifo.io.availability + rspFifo.io.pop.fire.asUInt))

    //wr
    mem.write(io.in.cmd.address, io.in.cmd.data, enable = io.in.fire && io.in.cmd.write, mask = if(withMask) io.in.cmd.mask else null)

    //rd
    val rsp = cloneOf(io.out)
    rsp.rsp.data := mem.readSync(io.in.cmd.address, enable = io.in.fire && !io.in.cmd.write)
    rsp.tag := RegNextWhen(io.in.tag, io.in.fire) 
    rsp.valid.setAsReg.clearWhen(rsp.ready).setWhen(io.in.fire && !(Bool(!withWriteRsp) && io.in.cmd.write)).init(False)

    val rspFifo = StreamFifo(
        cloneOf(rsp),
        depth = 2,
        latency = 1
    )
    rspFifo.io.push << rsp

    io.out << rspFifo.io.pop
}
*/