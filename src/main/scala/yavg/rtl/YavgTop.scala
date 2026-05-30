package yavg.rtl

import spinal.core._
import yavg.rtl.core.YavgCore
import yavg.{YavgCoreParam, YavgTopParam}

class YavgTop(tp: YavgTopParam, coreGen: YavgCoreParam => YavgCore)
  extends YavgJtagTop(tp, coreGen)

object YavgTopMain extends App {
  val tp = YavgTopParam()
  SpinalVerilog(new YavgTop(tp, cp => YavgCore.default(cp)))
}
