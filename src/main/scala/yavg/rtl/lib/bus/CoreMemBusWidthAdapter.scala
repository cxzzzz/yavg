package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib.{slave, master}

class CoreMemBusWidthAdapter[FT<: Data, TT<: Data](inputConfig: CoreMemBusConfig[FT, TT],
                                                   outputDataWidth: Int) extends Component {

  assert(inputConfig.dataWidth % outputDataWidth == 0 ||
    outputDataWidth%inputConfig.dataWidth == 0)

  case class OutTag() extends Bundle{
    val tag = cloneOf(inputConfig.tagGen)
    val idx = UInt(log2Up(inputConfig.dataWidth/outputDataWidth) bits)
  }

  val outputConfig = inputConfig.copy(dataWidth = outputDataWidth, tagGen = new OutTag())

  val io = new Bundle {
    val input = slave(CoreMemBus(inputConfig))
    val output = master(CoreMemBus(outputConfig.copy()))
  }
}
