package yavg.rtl.soc

import spinal.core._
import yavg.rtl.lib.plugin.FiberPlugin

class SocPipeliningPlugin extends FiberPlugin {

  override def isolateComponent: Boolean = false

  val pre = during init {
    host[SocBusService].pipelineLock.retain()
  }

  val logic = during build new Area {
    val bus = host[SocBusService]
    bus.topologyLock.await()

    bus.masters.foreach { m =>
      if (m.targets == Set(SocBusCategory.MEM)) {
        bus.ic.setPipelining(m.bus)(
          cmdValid = true,
          cmdReady = true,
          rspValid = true,
          rspReady = true
        )
      } else {
        bus.ic.setPipelining(m.bus)(
          cmdHalfRate = true,
          rspHalfRate = true
        )
      }
    }

    bus.pipelineLock.release()
  }
}
