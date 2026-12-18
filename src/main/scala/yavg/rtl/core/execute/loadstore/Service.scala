package yavg.rtl.core.execute.loadstore

import spinal.core._
import spinal.lib.bus.bmb.Bmb

trait LoadStoreService {
  val memIf: Vec[Bmb]
}
