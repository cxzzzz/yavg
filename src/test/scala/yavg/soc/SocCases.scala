package yavg.soc

import org.scalatest.Tag
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.lib.system.debugger.SystemDebuggerConfig
import yavg.YavgSocketParam
import yavg.isa.Yavg.{ADDI, LW}
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.PluginHierarchy._
import yavg.rtl.soc.{BmbMemPortPlugin, JtagPlugin, UartPlugin, YavgSoc, YavgSocketService}
import yavg.test.cases._
import yavg.test.runner._

class SocCases extends AnyFlatSpec with Matchers {
  private val defaultSp = YavgSocketParam()

  private val jtagSmokeCase = TestCase(
    name = "jtag_loader_smoke",
    description = "Load code and data over JTAG with readback verification",
    program = Program.empty
      .codeAt(0L)(
        ADDI().RS1(0).RD(1).IMM(0x20),
        LW().RS1(1).RD(2).IMM(0),
        ADDI().RS1(2).RD(3).IMM(1),
        Asm.EXIT()
      )
      .dataAt(0x20L, Array(0x78, 0x56, 0x34, 0x12))
  )

  private lazy val defaultRunner = SimRunner(
    YavgSoc.default(sp = defaultSp, coreGen = YavgCore.default),
    SocTarget(SocTarget.LoadMode.Backdoor)
  )

  private lazy val jtagRunner =
    defaultRunner.copy(target = SocTarget(SocTarget.LoadMode.Jtag))

  "jtag loader smoke" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("jtagLoader"),
  ) in {
    jtagRunner.run(jtagSmokeCase)
  }

  "mem access all regions" should "sim pass" taggedAs(
    new Tag("defaultConfig"), new Tag("memAccess"),
  ) in {
    val regions = defaultRunner.compiledHw.dut
      .platformConfig
      .linkerRegions
      .map(r => r.name -> r.mapping)
      .toMap
    defaultRunner.run(
      FuncDirectedCases.memAccess(
        globalMem = regions("RAM"),
        localMem = regions("LOCAL_MEM"),
        sharedMem = regions("SHARED_MEM")
      )
    )
  }

  for (tc <- KernelCases.all) {
    s"${tc.name} kernel" should "sim pass" taggedAs (
      new Tag("defaultConfig"),
      new Tag("kernel"),
      new Tag(s"${tc.name}Kernel")
    ) in {
      defaultRunner.run(tc)
    }
  }

  "external high-latency mem" should "pass JTAG load and kernel simulation" taggedAs(
    new Tag("externalMem")
  ) in {
    def extMemSoc: YavgSoc = {
      val soc = YavgSoc.base(sp = defaultSp, coreGen = YavgCore.default)
      val dram = new BmbMemPortPlugin(4 MiB, dataWidth = defaultSp.memDataWidth, addrPriority = 1)
      dram.allocate("ROM", 32 KiB)
      soc[YavgSocketService].setLocalMemMap(dram.allocate("LOCAL_MEM", 1024 KiB))
      dram.allocate("RAM", 1024 KiB)
      soc.addPlugins(
        Seq(
          dram,
          new UartPlugin(),
          new JtagPlugin(SystemDebuggerConfig(memAddressWidth = defaultSp.coreParam.addrWidth))
        )
      )
    }

    val extBackdoorRunner = SimRunner(
      extMemSoc,
      SocTarget(
        loadMode = SocTarget.LoadMode.Backdoor,
        extMemTiming = () => BmbSimResponder.Timing.Fixed(responseDelay = 25, cmdInterval = 2)
      ),
      workspaceName = Some("YavgSocExtMem")
    )
    val extJtagRunner = extBackdoorRunner.copy(
      target = SocTarget(
        loadMode = SocTarget.LoadMode.Jtag,
        extMemTiming = () => BmbSimResponder.Timing.Fixed(responseDelay = 5)
      )
    )

    extJtagRunner.run(jtagSmokeCase)
    extBackdoorRunner.run(KernelCases.find("vectorAdd").get)
  }
}
