package yavg.rtl.core.execute.loadstore

import spinal.core._
import yavg.rtl.lib.bus.CoreMemBus

trait LoadStoreService{
  val memIf : Vec[CoreMemBus[DataMemFlags,Bits]]
}

case class DataMemFlags() extends Bundle{
  val fence = Bool()
}
