package yavg.rtl.lib.mem

import spinal.core._
import spinal.lib.bus.misc.SizeMapping
import spinal.lib.{StreamArbiterFactory, StreamDemux, StreamDemuxOh, master, slave}

class CoreMemDecoder[FT<: Data, TT<: Data](config: CoreMemBusConfig[FT, TT],
                                           maps: Seq[SizeMapping]) extends Component {
  val io = new Bundle {
    val input = slave(CoreMemBus(config))
    val outputs = Vec.fill(maps.size)(master(CoreMemBus(config)))
  }

  // req
  val reqHits = maps.map(_.hit(io.input.req.address))
  val demuxedReqs = StreamDemuxOh(io.input.req, reqHits)
  io.outputs.zip(demuxedReqs).foreach { case (output, req) =>
    output.req << req
  }

  // rsp
  val arbiteredRsp = StreamArbiterFactory().roundRobin.on(io.outputs.map(_.rsp))
  io.input.rsp << arbiteredRsp
}
