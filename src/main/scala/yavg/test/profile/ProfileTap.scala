package yavg.test.profile

import spinal.core._
import spinal.lib.misc.pipeline.Node
import yavg.rtl.core.YavgCore
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.pipeline.PipelineBuilderPlugin

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.IdentityHashMap
import scala.collection.mutable

/** Test-only zero-logic sink component gathering profiler signals under `profileTap`
  * so Verilator can restrict waveform tracing via [[ProfileTap.writeVlt]].
  */
final class ProfileTap private (
    private val tappedPorts: IdentityHashMap[Data, Data]
) {
  def pathOf(d: Data): Option[String] =
    Option(tappedPorts.get(d)).map(Topology.defaultRtlPath)
}

object ProfileTap {
  val InstanceName = "profileTap"

  private val VltContent: String =
    s"""`verilator_config
       |tracing_off -scope "*"
       |tracing_on -scope "*.$InstanceName" -levels 0
       |""".stripMargin

  def writeVlt(outFile: File): File = {
    Option(outFile.getParentFile).foreach(_.mkdirs())
    Files.writeString(outFile.toPath, VltContent, StandardCharsets.UTF_8)
    outFile
  }

  /** Must be called inside `Fiber.check` (NOT `Fiber.patch`):
    * `PipelineBuilderPlugin.buildLink` calls `Fiber.awaitCheck()` before `Builder(links)`,
    * so awaiting `buildLink.get` inside `Fiber.patch` would deadlock.
    */
  def attach(
      dut: Component,
      cores: Seq[YavgCore],
      clockDomain: ClockDomain
  ): ProfileTap = {
    cores.foreach(_.host.list[PipelineBuilderPlugin].foreach(_.buildLink.get))

    val tappedPorts = new IdentityHashMap[Data, Data]()
    val coreSignals = cores.zipWithIndex.flatMap { case (core, coreId) =>
      collectCoreSignals(core, coreId)
    }

    dut.rework {
      require(
        !dut.children.exists(_.getName() == InstanceName),
        s"DUT '${dut.definitionName}' already contains a child named '$InstanceName'"
      )
      val tapComp = new Component {
        setDefinitionName("ProfileTap")
        setName(InstanceName)
      }

      val usedNames = mutable.HashSet[String]()

      def wireTap(rawName: String, key: Data, driver: => Data): Unit = {
        if (Topology.hasSignalBits(key) && !tappedPorts.containsKey(key)) {
          val portName = Topology.disambiguate(sanitize(rawName), usedNames)
          val port = tapComp.rework {
            val p = in(cloneOf(key))
            p.setName(portName)
            p.dontSimplifyIt()
            p
          }
          port.assignFrom(driver)
          tappedPorts.put(key, port)
        }
      }

      // Clock/reset use readClockWire/readResetWire so PhasePullClockDomains wires them cleanly
      if (clockDomain.clock != null) {
        wireTap("clk", clockDomain.clock, clockDomain.readClockWire)
      }
      if (clockDomain.hasResetSignal) {
        wireTap("reset", clockDomain.reset, clockDomain.readResetWire)
      }

      for ((rawName, sig) <- coreSignals) {
        wireTap(rawName, sig, pullInto(dut, sig))
      }
    }

    new ProfileTap(tappedPorts)
  }

  private def collectCoreSignals(core: YavgCore, coreId: Int): Seq[(String, Data)] = {
    val prefix = s"c${coreId}_"
    val resolved = Topology.resolveCore(core)
    warpStatusSignals(core, prefix) ++
      nodeCtrlSignals(resolved, prefix) ++
      nodePayloadSignals(resolved, prefix)
  }

  private def warpStatusSignals(core: YavgCore, prefix: String): Seq[(String, Data)] =
    core.host.get[ScheduleService].toSeq.flatMap { sch =>
      val ws = sch.getWarpStatusIf
      Seq(
        s"${prefix}ws_activeWarps" -> ws.activeWarps,
        s"${prefix}ws_stalledWarps" -> ws.stalledWarps
      ) ++ ws.activeThreads.zipWithIndex.map { case (t, wid) =>
        s"${prefix}ws_activeThreads_$wid" -> t
      }
    }

  private def nodeCtrlSignals(
      resolved: Topology.ResolvedCore,
      prefix: String
  ): Seq[(String, Data)] =
    resolved.nodes.flatMap { rn =>
      val n = rn.node
      Seq(
        "valid" -> n.ctrl.valid,
        "ready" -> n.ctrl.ready,
        "cancel" -> n.ctrl.cancel
      ).flatMap { case (suffix, opt) =>
        opt.map(d => s"$prefix${rn.id}_$suffix" -> d)
      }
    }

  private def nodePayloadSignals(
      resolved: Topology.ResolvedCore,
      prefix: String
  ): Seq[(String, Data)] = {
    val cp = resolved.core.cp
    val targets: Seq[(Option[Topology.ResolvedNode], Seq[(String, NamedType[_ <: Data])])] = Seq(
      findSourceNode(resolved) -> Seq(
        "pc" -> cp.pc,
        "warpId" -> cp.warpId,
        "threadMask" -> cp.threadMask
      ),
      findInstrNode(resolved) -> Seq(
        "pc" -> cp.pc,
        "instr" -> cp.instr,
        "threadMask" -> cp.threadMask
      )
    )
    targets.flatMap { case (nodeOpt, fields) =>
      nodeOpt.toSeq.flatMap { rn =>
        fields.flatMap { case (name, tpe) =>
          rn.payloadOf(tpe).map(d => s"$prefix${rn.id}_$name" -> d)
        }
      }
    }
  }

  // Mirrors CoreTopology.find_source_node() in tools/profiler/src/yavg_profiler/topology.py
  private def findSourceNode(resolved: Topology.ResolvedCore): Option[Topology.ResolvedNode] = {
    val downNodes = resolved.links.flatMap(_.link.downs).toSet
    val entryPlugins = resolved.plugins
      .filter(p => p.service.headNodes.isEmpty && p.parent.isEmpty)
      .map(_.name)
      .toSet
    val hasValid: Node => Boolean = _.ctrl.valid.exists(Topology.hasSignalBits)

    resolved.nodes
      .find(rn =>
        rn.owner.exists(entryPlugins.contains) &&
          !downNodes.contains(rn.node) &&
          hasValid(rn.node)
      )
      .orElse {
        val nodeByRef = resolved.nodes.map(rn => rn.node -> rn).toMap
        resolved.plugins
          .filter(p => entryPlugins.contains(p.name))
          .flatMap(_.service.tailNodes)
          .flatMap(nodeByRef.get)
          .find(rn => hasValid(rn.node))
      }
  }

  // Mirrors CoreTopology.find_instr_node() in tools/profiler/src/yavg_profiler/topology.py
  private def findInstrNode(resolved: Topology.ResolvedCore): Option[Topology.ResolvedNode] = {
    val cp = resolved.core.cp
    resolved.nodes.find { rn =>
      rn.node.ctrl.valid.exists(Topology.hasSignalBits) &&
      rn.payloadOf(cp.pc).isDefined &&
      rn.payloadOf(cp.instr).isDefined
    }
  }

  private def pullInto(dut: Component, sig: Data): Data =
    if (sig.component == null || sig.component == dut) sig else sig.pull()

  private def sanitize(name: String): String =
    name.map(c => if (c.isLetterOrDigit || c == '_') c else '_')
}
