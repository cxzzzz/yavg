package yavg.rtl.soc

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import spinal.core._
import spinal.lib.system.debugger.SystemDebuggerConfig
import yavg.{YavgCoreParam, YavgSocParam, YavgSocketParam}
import yavg.emu.ctx.mem.MmioModel
import yavg.rtl.core.YavgCore
import yavg.rtl.lib.plugin.FiberComponent
import yavg.rtl.lib.plugin.PluginHierarchy._

case class SocPlatformConfig(
    headerDefines: Seq[(String, BigInt)],
    linkerRegions: Seq[LinkerRegion],
    linkerSymbols: Seq[(String, BigInt)]
) {
  private def hex32(v: BigInt): String = f"0x${v.toLong & 0xffffffffL}%08x"

  private def formatSize(bytes: BigInt): String = {
    val b = bytes.toLong
    if (b >= 1024 && (b % 1024 == 0)) s"${b / 1024}K" else b.toString
  }

  def renderMemLd(platformName: String): String = {
    val maxNameLen = linkerRegions.map(_.name.length).reduceOption(_ max _).getOrElse(0)
    val regionLines = linkerRegions
      .sortBy(_.mapping.base)
      .map { r =>
        val padded = r.name.padTo(maxNameLen, ' ')
        s"    $padded : ORIGIN = ${hex32(r.mapping.base)}, LENGTH = ${formatSize(r.mapping.size)}"
      }
      .mkString("\n")
    val symbolLines = linkerSymbols
      .map { case (k, v) => s"$k = ${formatSize(v)};" }
      .mkString("\n")

    s"""/* AUTO-GENERATED from YavgSoc (platform: $platformName). Do not edit manually. */
       |MEMORY {
       |$regionLines
       |}
       |
       |$symbolLines
       |""".stripMargin
  }

  def renderPlatformHeader(platformName: String): String = {
    val defineLines = headerDefines
      .map { case (k, v) =>
        val formatted = if (k.endsWith("_ADDR")) hex32(v) else v.toString
        s"#define $k $formatted"
      }
      .mkString("\n")

    s"""/* AUTO-GENERATED from YavgSoc (platform: $platformName). Do not edit manually. */
       |#pragma once
       |
       |$defineLines
       |""".stripMargin
  }

  def writeTo(dir: Path, platformName: String): Unit = {
    Files.createDirectories(dir)
    Files.write(dir.resolve("platform_mem.ld"), renderMemLd(platformName).getBytes(StandardCharsets.UTF_8))
    Files.write(dir.resolve("yavg_platform.h"), renderPlatformHeader(platformName).getBytes(StandardCharsets.UTF_8))
  }
}

class YavgSoc extends FiberComponent {
  def mmioModels: Seq[MmioModel] =
    host.list[MmioModelProvider].map(_.mmioModel).toSeq

  def platformConfig: SocPlatformConfig = {
    def ensureUnique(kind: String, names: Seq[String]): Unit = {
      val dups = names.groupBy(identity).collect { case (k, vs) if vs.size > 1 => k }.toSeq.sorted
      require(
        dups.isEmpty,
        s"Duplicate $kind exported by SoC plugins: ${dups.mkString(", ")} (use .withHeaderPrefix(...) to disambiguate)"
      )
    }

    val contributors = host.list[SocPlatformContributor].toSeq
    val defines = contributors.flatMap(_.headerDefines)
    val regions = contributors.flatMap(_.linkerRegions)
    val symbols = contributors.flatMap(_.linkerSymbols)

    ensureUnique("header define", defines.map(_._1))
    ensureUnique("linker region", regions.map(_.name))
    ensureUnique("linker symbol", symbols.map(_._1))

    SocPlatformConfig(defines, regions, symbols)
  }
}

object YavgSoc {
  def base(
      sp: YavgSocketParam = YavgSocketParam(),
      socParam: YavgSocParam = YavgSocParam(),
      coreGen: YavgCoreParam => YavgCore = YavgCore.default
  ): YavgSoc =
    (new YavgSoc).addPlugins(
      Seq(
        new SocBusPlugin(socParam),
        new SocPipeliningPlugin(),
        new SocCtrlPlugin(sp.coreParam.xlen),
        new YavgSocketPlugin(sp, coreGen)
      )
    )

  def default(
      sp: YavgSocketParam = YavgSocketParam(),
      coreGen: YavgCoreParam => YavgCore = YavgCore.default
  ): YavgSoc = {
    val soc = base(sp = sp, coreGen = coreGen)

    val rom = new OnChipRamPlugin(32 KiB, dataWidth = sp.memDataWidth, addrPriority = 2)
    rom.allocate("ROM")

    val localRam = new OnChipRamPlugin(1024 KiB, dataWidth = sp.memDataWidth, addrPriority = 1)
    soc[YavgSocketService].setLocalMemMap(localRam.allocate("LOCAL_MEM"))

    val mainRam = new OnChipRamPlugin(1024 KiB, dataWidth = sp.memDataWidth, addrPriority = 1)
    mainRam.allocate("RAM")

    soc.addPlugins(
      Seq(
        rom,
        localRam,
        mainRam,
        new UartPlugin(),
        new JtagPlugin(SystemDebuggerConfig(memAddressWidth = sp.coreParam.addrWidth))
      )
    )
  }

  /** Elaborates `socGen` into `build/.inspect` to resolve all plugin addresses and services. */
  def inspect(socGen: => YavgSoc, clkFreq: HertzNumber = 20 MHz): YavgSoc = synchronized {
    val dir = Paths.get("build/.inspect")
    Files.createDirectories(dir)
    SpinalConfig(
      defaultClockDomainFrequency = FixedFrequency(clkFreq),
      targetDirectory = dir.toString
    ).generateVerilog(socGen).toplevel
  }
}

object YavgSocMain extends App {
  val workDir = Paths.get(args.headOption.getOrElse("build/yavg_soc"))
  val rtlDir = workDir.resolve("rtl")
  Files.createDirectories(rtlDir)

  val report = SpinalConfig(
    defaultClockDomainFrequency = FixedFrequency(20 MHz),
    targetDirectory = rtlDir.toString
  ).withPluginHierarchy()
    .generateVerilog(YavgSoc.default())

  report.toplevel.platformConfig.writeTo(workDir.resolve("platform"), "yavg_soc")
}
