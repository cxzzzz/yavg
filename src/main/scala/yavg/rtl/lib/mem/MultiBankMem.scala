package yavg.rtl.lib.mem

import spinal.core._
import spinal.lib.{StreamArbiterFactory, StreamDemux}
import yavg.rtl.lib.mem.{CoreMemBus, CoreMemBusConfig, CoreMemBusReq, CoreMemBusRsp}

class MultiBankMem[FT<:Data, TT<:Data](memSize:Int, bankNum:Int, portNum:Int,
                                       busConfig: CoreMemBusConfig[FT, TT], withWriteRsp:Boolean = false) extends Component {
    import busConfig._
    val io = new Bundle {
        val bus = Vec.fill(portNum){CoreMemBus(busConfig)}
    }

    case class demuxBusTag() extends Bundle {
        val portIdx = UInt(log2Up(portNum) bits)
        val tag = cloneOf(tagGen)
    }
    val demuxedBusConfig = busConfig.copy(
        tagGen = demuxBusTag()
    )

    val memDepth = memSize / (bankNum * dataWidth / 8)
    val banks = Seq.fill(bankNum){
        new SinglePortMem(depth = memDepth, config = demuxedBusConfig)
    }

    val demuxedReqs = Vec.fill(bankNum){
        Vec.fill(portNum){CoreMemBusReq(demuxedBusConfig)}
    }
    val demuxedRsps = Vec.fill(portNum){
        Vec.fill(bankNum){CoreMemBusRsp(demuxedBusConfig)}
    }


    for (i <- 0 until portNum) new Area{
        val reqDemux = new StreamDemux(CoreMemBusReq(demuxedBusConfig), bankNum)

        val addrInBank = UInt(log2Up(memDepth) bits)
        val bankIdx = UInt(log2Up(bankNum) bits)
        val addrInWord = UInt(log2Up(dataWidth/8) bits)
        (addrInBank, bankIdx, addrInWord) := io.bus(i).req.address
        when(io.bus(i).req.valid){
            assert(addrInWord === 0)
        }
        reqDemux.io.input.translateFrom(io.bus(i).req){
            (dst, src) => {
                dst.assignSomeByName(src)
                dst.tag.portIdx := i
                dst.tag.tag := src.tag
            }
        }
        reqDemux.io.select := bankIdx
        for(j <- 0 until bankNum) {
           reqDemux.io.outputs(j) >> demuxedReqs(j)(i)
        }
    }

    for (i <- 0 until bankNum){
        val arbiter = StreamArbiterFactory().roundRobin.buildOn(demuxedReqs(i))
        val bankReq = arbiter.io.output.toFlow

        banks(i).io.bus.req  << arbiter.io.output


        val rspDemux = new StreamDemux(CoreMemBusRsp(demuxedBusConfig), portNum)
        rspDemux.io.input << banks(i).io.bus.rsp
        rspDemux.io.select := banks(i).io.bus.rsp.tag.portIdx

        for(j <- 0 until portNum) {
            rspDemux.io.outputs(j) >> demuxedRsps(j)(i)
        }
    }

    for(i <- 0 until portNum) {
        val arbiter = StreamArbiterFactory().roundRobin.buildOn(demuxedRsps(i))
        for(j <- 0 until bankNum) {
            arbiter.io.inputs(j) << demuxedRsps(i)(j)
        }
        io.bus(i).rsp.translateFrom(arbiter.io.output){
            (dst, src) => {
                dst.assignSomeByName(src)
                dst.tag := src.tag.tag
            }
        }
    }
}
