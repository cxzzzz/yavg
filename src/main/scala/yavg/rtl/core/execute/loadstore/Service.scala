package yavg.rtl.core.execute.loadstore

import yavg.rtl.lib.bus.simd.SimdBus

trait LoadStoreService {
  val memIf: SimdBus
}
