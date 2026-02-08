package yavg.rtl.lib.mem

import spinal.core._
import spinal.lib.bus.simple.{PipelinedMemoryBusCmd, PipelinedMemoryBusConfig, PipelinedMemoryBusRsp}
import spinal.lib.{Stream, StreamFifo, master, slave}

class SinglePortMem[FT<:Data, TT<:Data](depth:Int, config:CoreMemBusConfig[FT, TT]) extends Component {

    import config._
    val io = new Bundle {
        val bus = slave(CoreMemBus(config))
    }

    val mem = new Mem(Bits(config.dataWidth bits), depth)

    val req = io.bus.req.continueWhen((Bool(!withWriteRsp) && io.bus.req.write) || (rspFifo.io.availability > rsp.valid.asUInt))
    req.freeRun()

    val rsp = cloneOf(io.bus.rsp)
    rsp.data := mem.readWriteSync(io.bus.req.address, io.bus.req.data, enable = io.bus.req.fire, write = io.bus.req.write
        , mask = io.bus.req.mask)
    rsp.tag := RegNextWhen(io.bus.req.tag, io.bus.req.fire)
    rsp.valid.setAsReg.clearWhen(rsp.ready).setWhen(io.bus.req.fire && !(Bool(!withWriteRsp) && io.bus.req.write)).init(False)

    when(rsp.valid){
        assert(rsp.fire)
    }

    val rspFifo = StreamFifo(
        cloneOf(rsp),
        depth = 2,
        latency = 1
    )
    rspFifo.io.push << rsp
    io.bus.rsp << rspFifo.io.pop
}