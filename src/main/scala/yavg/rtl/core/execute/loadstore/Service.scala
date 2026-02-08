package yavg.rtl.core.execute.loadstore

import spinal.core._
import yavg.rtl.lib.mem.CoreMemBus

trait LoadStoreService[FT <: Data]{
  def memIf : Vec[CoreMemBus[FT,Bits]]
}

case class LoadStoreMemFlags() extends Bundle{
  val fence = Bool()
}
