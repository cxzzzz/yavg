package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._

class CoreMemBusArbiter[FT<: Data, TT<: Data](inputConfig: CoreMemBusConfig[FT, TT],
                                              inputNum:Int,
                                              arbiterFactory: StreamArbiterFactory =
                                             StreamArbiterFactory().roundRobin ) extends Component {

  case class OutputTag() extends Bundle{
    val tag = cloneOf(inputConfig.tagGen)
    val idx = UInt(log2Up(inputNum) bits)
  }

  val outputConfig = inputConfig.copy(tagGen = new OutputTag())

  val io = new Bundle {
    val inputs = Vec.fill(inputNum)(slave(CoreMemBus(inputConfig)))
    val output = master(CoreMemBus(outputConfig))
  }

  val reqArbiter= arbiterFactory.buildOn(io.inputs.map(_.req))
  val arbiteredReq = CoreMemBusReq(inputConfig)
  arbiteredReq.translateFrom(reqArbiter.io.output){
    case (dst, src) => dst := src
  }

  io.output.req.connectFrom(arbiteredReq,// CoreMemBusReq(inputConfig)),
    tagAssignment = (dst:OutputTag, src:TT) => {
      dst.idx := reqArbiter.io.chosen
      dst.tag := src
    }
  )

  val demuxedRsps = StreamDemux(io.output.rsp, io.output.rsp.tag.idx, inputNum)
  for(i <- 0 until inputNum) {
    val demuxedRsp = CoreMemBusRsp(outputConfig)
    demuxedRsp.translateFrom(demuxedRsps(i)){
      case (dst, src) => dst := src
    }
    io.inputs(i).rsp.connectFrom(demuxedRsp,
      tagAssignment = (dst:TT, src:OutputTag) => {
        dst := src.tag
      }
    )
  }
}

object CoreMemBusArbiter{
  def apply[FT<: Data, TT<: Data](inputs: Seq[CoreMemBus[FT, TT]],
                                  arbiterFactory: StreamArbiterFactory =
                                  StreamArbiterFactory().roundRobin)  = {
    require(
      inputs.forall(_.config.withWriteRsp == inputs.head.config.withWriteRsp),
      "CoreMemBusArbiter inputs must agree on withWriteRsp"
    )
    val arbiter = new CoreMemBusArbiter[FT, TT](inputs.head.config, inputs.size, arbiterFactory)
    for(i <- 0 until inputs.size){
      arbiter.io.inputs(i) << inputs(i)
    }
    arbiter.io.output
  }
}
