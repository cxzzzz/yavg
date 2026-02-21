package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib.bus.misc.{AddressMapping, DefaultMapping, SizeMapping}
import spinal.lib.{StreamArbiterFactory, StreamDemuxOh, master, slave}

class CoreMemBusDecoder[FT<: Data, TT<: Data](config: CoreMemBusConfig[FT, TT],
                                              maps: Seq[AddressMapping]) extends Component {
  val io = new Bundle {
    val input = slave(CoreMemBus(config))
    val outputs = Vec.fill(maps.size)(master(CoreMemBus(config)))
  }

  // req
  val reqHitsWithoutDefault = maps.map{
    case DefaultMapping => False
    case map => map.hit(io.input.req.address)
  }
  val reqHits = maps.zip(reqHitsWithoutDefault).map{
    case (DefaultMapping, _) => !reqHitsWithoutDefault.reduce(_ || _)
    case (_, hit) => hit
  }
  val demuxedReqs = StreamDemuxOh(io.input.req, reqHits)
  for (i <- 0 until maps.size) {
    io.outputs(i).req.translateFrom(demuxedReqs(i)){
      case (dst, src)  => {
        dst.data := src.data
        dst.write := src.write
        dst.address := (if(maps(i) == DefaultMapping) src.address else maps(i).removeOffset(src.address).resized)
        dst.flags := src.flags
        dst.tag := src.tag
        dst.mask := src.mask
      }
    }
  }

  when(io.input.req.valid){
    assert(io.outputs.map(_.req.valid).reduce(_ || _), "No mapping found")
  }

  // rsp
  val arbiteredRsp = StreamArbiterFactory().roundRobin.on(io.outputs.map(_.rsp))
  io.input.rsp << arbiteredRsp
}
