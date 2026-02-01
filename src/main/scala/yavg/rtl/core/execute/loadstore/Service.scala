package yavg.rtl.core.execute.loadstore

import spinal.core._
import yavg.rtl.core.fetch.MemBusIf

trait LoadStoreService[FT <: Data]{
  def memIf : Vec[MemBusIf[FT,Bits]]
}

case class LoadStoreMemFlags() extends Bundle{
  val fence = Bool()
}
