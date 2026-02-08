package yavg.rtl.core.execute.loadstore

import spinal.core._
import yavg.rtl.lib.MemBus

trait LoadStoreService[FT <: Data]{
  def memIf : Vec[MemBus[FT,Bits]]
}

case class LoadStoreMemFlags() extends Bundle{
  val fence = Bool()
}
