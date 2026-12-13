package yavg.rtl

import spinal.core._
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.{YavgCoreParam, YavgTopParam}

class YavgTop(tp: YavgTopParam, coreGen: YavgCoreParam => YavgCore)
  extends YavgJtagTop(tp, coreGen)

object YavgTopMain extends App {
  val tp = YavgTopParam()
  SpinalConfig()
    .withPluginHierarchy()
    .generateVerilog(new YavgTop(tp, cp => YavgCore.default(cp)))
}
