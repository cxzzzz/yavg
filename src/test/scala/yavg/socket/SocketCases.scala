package yavg.test.socket

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import yavg.YavgSocketParam
import yavg.rtl.core.YavgCore
import yavg.rtl.soc.{YavgSoc, YavgSocketService}
import yavg.rtl.socket.YavgSocket
import yavg.test.cases._
import yavg.test.runner._

class SocketCases extends AnyFlatSpec with Matchers {
  private val defaultSp = YavgSocketParam()
  private lazy val refSoc = YavgSoc.inspect(YavgSoc.default(sp = defaultSp))

  private lazy val defaultRunner = {
    val soc = refSoc
    val addrMap = soc[YavgSocketService].socket.addrMap
    SimRunner(
      new YavgSocket(defaultSp, addrMap, YavgCore.default),
      SocketTarget(soc)
    )
  }

  "sharedMem rw" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("sharedMemRW"),
  ) in {
    val regions = refSoc.platformConfig.linkerRegions.map(r => r.name -> r.mapping).toMap
    defaultRunner.run(
      FuncDirectedCases.memAccess(
        globalMem = regions("RAM"),
        localMem = regions("LOCAL_MEM"),
        sharedMem = regions("SHARED_MEM")
      )
    )
  }

  "transpose kernel" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("kernel"), new Tag("transposeKernel")
  ) in {
    defaultRunner.run(KernelCases.find("transpose").get)
  }
}
