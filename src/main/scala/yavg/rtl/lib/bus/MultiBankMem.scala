package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib.{StreamArbiterFactory, StreamDemux, slave}

class MultiBankMem[FT<:Data, TT<:Data](memSize:BigInt, bankNum:Int, portNum:Int,
                                       busConfig: CoreMemBusConfig[FT, TT], withWriteRsp:Boolean = false) extends Component {

    assert(log2Up(memSize) == busConfig.addrWidth)
    import busConfig._
    val io = new Bundle {
        val bus = Vec.fill(portNum){slave(CoreMemBus(busConfig))}
    }

    case class demuxBusTag() extends Bundle {
        val portIdx = UInt(log2Up(portNum) bits)
        val tag = cloneOf(tagGen)
    }

    val demuxedBusConfig = busConfig.copy(
        tagGen = demuxBusTag(),
        addrWidth = log2Up(memSize/bankNum)
    )

    val banks = Seq.fill(bankNum){
        new SinglePortMem(memSize = memSize/bankNum, config = demuxedBusConfig)
    }

    val demuxedReqs = Vec.fill(bankNum){
        Vec.fill(portNum){CoreMemBusReq(demuxedBusConfig)}
    }
    val demuxedRsps = Vec.fill(portNum){
        Vec.fill(bankNum){CoreMemBusRsp(demuxedBusConfig)}
    }


    for (i <- 0 until portNum) new Area{
        val reqDemux = new StreamDemux(CoreMemBusReqPayload(demuxedBusConfig), bankNum)

        val addrInBank = UInt(log2Up(memSize/bankNum) bits)
        val bankIdx = UInt(log2Up(bankNum) bits)
        (addrInBank(log2Up(dataWidth/8) until addrInBank.getWidth) , bankIdx,addrInBank(0 until log2Up(dataWidth/8)) ) := io.bus(i).req.address
        when(io.bus(i).req.valid){
            assert(addrInBank(0 until log2Up(dataWidth/8)) === 0)
        }
        reqDemux.io.input.translateFrom(io.bus(i).req){
            (dst, src) => {
                dst.data := src.data
                dst.mask := src.mask
                dst.write := src.write
                dst.flags := src.flags
                dst.address := addrInBank
                dst.tag.tag := src.tag
                dst.tag.portIdx := i
                //dst.assignSomeByName(src)
                //dst.tag.portIdx := i
                //dst.tag.tag := src.tag
            }
        }
        reqDemux.io.select := bankIdx
        for(j <- 0 until bankNum) {
           reqDemux.io.outputs(j) <> demuxedReqs(j)(i)
        }
    }

    for (i <- 0 until bankNum){
        val arbiter = StreamArbiterFactory().roundRobin.buildOn(demuxedReqs(i))
        banks(i).io.bus.req  << arbiter.io.output

        val rspDemux = new StreamDemux(CoreMemBusRspPayload(demuxedBusConfig), portNum)
        rspDemux.io.input << banks(i).io.bus.rsp
        rspDemux.io.select := banks(i).io.bus.rsp.tag.portIdx

        for(j <- 0 until portNum) {
            rspDemux.io.outputs(j) >> demuxedRsps(j)(i)
        }
    }

    for(i <- 0 until portNum) {
        val arbiter = StreamArbiterFactory().roundRobin.buildOn(demuxedRsps(i))
        val arbiteredRsp = CoreMemBusRsp(demuxedBusConfig)
        arbiteredRsp.translateFrom(arbiter.io.output){
            case (dst, src) => dst := src
        }
        io.bus(i).rsp.connectFrom(arbiteredRsp,
            tagAssignment = (dst:TT, src:demuxBusTag) => dst := src.tag
        )
    }
}
