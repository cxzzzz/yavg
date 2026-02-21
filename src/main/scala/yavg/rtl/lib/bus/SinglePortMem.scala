package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib.{StreamFifo, slave}

class SinglePortMem[FT<:Data, TT<:Data](memSize:BigInt, config:CoreMemBusConfig[FT, TT]) extends Component {
    assert(config.dataWidth%8 == 0)
    assert(log2Up(memSize) == config.addrWidth)
    val depth = memSize / (config.dataWidth/8)

    import config._
    val io = new Bundle {
        val bus = slave(CoreMemBus(config))
    }

    val mem = new Mem(Bits(config.dataWidth bits), depth.toInt)

    val rsp = CoreMemBusRsp(config)
    val rspFifo = StreamFifo(
        rsp.payloadType,
        depth = 2,
        latency = 1
    )

    val reqMemAddr = UInt(log2Up(memSize/(dataWidth/8)) bits)
    val reqMemOffset = UInt(log2Up(dataWidth/8) bits)
    (reqMemAddr, reqMemOffset) := io.bus.req.address
    when(io.bus.req.fire){
        assert(reqMemOffset === 0)
    }

    rsp.data := mem.readWriteSync(reqMemAddr, io.bus.req.data, enable = io.bus.req.fire, write = io.bus.req.write
        , mask = io.bus.req.mask)
    rsp.tag := RegNextWhen(io.bus.req.tag, io.bus.req.fire)
    rsp.valid.setAsReg.clearWhen(rsp.ready).setWhen(io.bus.req.fire && !(Bool(!withWriteRsp) && io.bus.req.write)).init(False)

    val req = io.bus.req.continueWhen((Bool(!withWriteRsp) && io.bus.req.write) || (rspFifo.io.availability > rsp.valid.asUInt))
    req.freeRun()

    when(rsp.valid){
        assert(rsp.fire)
    }

    rspFifo.io.push << rsp
    io.bus.rsp << rspFifo.io.pop
}