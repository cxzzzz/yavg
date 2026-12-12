package yavg.test.profile

import spinal.core._
import spinal.lib.misc.pipeline.{Link, NamedTypeKey, Node}
import upickle.implicits.key
import yavg.YavgCoreParam
import yavg.lib.plugin.Plugin
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.misc.{PipelineBuilderPlugin, PipelineService}

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.collection.immutable.ListMap
import scala.collection.mutable
import scala.language.reflectiveCalls

case class Topology(
    version: Int,
    top: String,
    clock: String,
    reset: Option[String],
    cores: Seq[CoreTopology]
) {
  def toJson: String = Topology.serialize(this)

  def writeTo(outFile: File): Unit = {
    val parent = outFile.getParentFile
    if (parent != null && !parent.exists()) {
      parent.mkdirs()
    }
    Files.writeString(outFile.toPath, toJson, StandardCharsets.UTF_8)
  }
}

case class CoreTopology(
    coreId: Int,
    corePath: String,
    params: CoreParams,
    plugins: Seq[PluginInfo],
    nodes: Seq[NodeInfo],
    links: Seq[LinkInfo],
    warpStatus: Option[WarpStatusInfo],
    isa: Seq[IsaEntry]
)

case class CoreParams(
    warpNum: Int,
    threadNumPerWarp: Int,
    xlen: Int,
    pcWidth: Int,
    instrWidth: Int,
    uuidWidth: Int
)

case class PluginInfo(
    name: String,
    @key("class") className: String,
    parent: Option[String],
    headNodes: Seq[String],
    tailNodes: Seq[String]
)

case class NodeInfo(
    id: String,
    owner: Option[String],
    valid: Option[String],
    ready: Option[String],
    cancel: Option[String],
    payloads: Map[String, String]
)

case class LinkInfo(
    `type`: String,
    owner: Option[String],
    ups: Seq[String],
    downs: Seq[String]
)

case class WarpStatusInfo(
    activeWarps: Option[String],
    stalledWarps: Option[String],
    warpPCs: Seq[String],
    activeThreads: Seq[String]
)

case class IsaEntry(
    name: String,
    unit: String,
    mask: String,
    value: String
)

/** Extracts the elaborated PipelineService Node/Link DAG from [[YavgCore]]
  * instances and serializes it to JSON for offline waveform profiling.
  */
object Topology {

  val SchemaVersion = 1

  // --- JSON serialization (write-only) ---

  private object Pickler extends upickle.AttributeTagged {
    override implicit def OptionWriter[T: Writer]: Writer[Option[T]] =
      implicitly[Writer[T]].comap[Option[T]] {
        case None    => null.asInstanceOf[T]
        case Some(x) => x
      }
  }

  import Pickler._

  private implicit val coreParamsW: Writer[CoreParams] = macroW
  private implicit val pluginInfoW: Writer[PluginInfo] = macroW
  private implicit val nodeInfoW: Writer[NodeInfo] = macroW
  private implicit val linkInfoW: Writer[LinkInfo] = macroW
  private implicit val warpStatusInfoW: Writer[WarpStatusInfo] = macroW
  private implicit val isaEntryW: Writer[IsaEntry] = macroW
  private implicit val coreTopologyW: Writer[CoreTopology] = macroW
  private implicit val topologyW: Writer[Topology] = macroW

  private def serialize(topology: Topology): String =
    Pickler.write(topology, indent = 2) + "\n"

  // --- Pure extraction from elaborated SpinalHDL components ---

  private case class ResolvedPlugin(
      service: PipelineService,
      name: String,
      parent: Option[String],
      depth: Int
  )

  private case class ResolvedLink(
      link: Link,
      owner: Option[String]
  )

  private case class ResolvedNode(
      node: Node,
      id: String,
      owner: Option[String]
  )

  def defaultRtlPath(d: Data): String =
    if (d.component == null) d.getName() else d.getRtlPath(".")

  def extract[T <: Component](
      dut: T,
      cores: Seq[YavgCore],
      clockDomain: ClockDomain,
      pathOf: Data => String = defaultRtlPath
  ): Topology = Topology(
    version = SchemaVersion,
    top = dut.definitionName,
    clock = pathOf(clockDomain.clock),
    reset = Option(clockDomain.reset).flatMap(nonEmptyPath(_, pathOf)),
    cores = cores.zipWithIndex.map { case (core, id) =>
      extractCore(core, id, pathOf)
    }
  )

  private def extractCore(
      core: YavgCore,
      coreId: Int,
      pathOf: Data => String
  ): CoreTopology = {
    val cp = core.cp

    // Phase 1: resolve graph elements, ownership, and stable IDs
    val plugins = resolvePlugins(core)
    val links = resolveLinks(core, plugins)
    val nodes = resolveNodes(plugins, links)
    val nodeIdOf = nodes.map(rn => rn.node -> rn.id).toMap

    // Phase 2: project resolved graph and core metadata into output models
    CoreTopology(
      coreId = coreId,
      corePath = core.getRtlPath("."),
      params = toCoreParams(cp),
      plugins = plugins.map(toPluginInfo(_, nodeIdOf)),
      nodes = nodes.map(toNodeInfo(cp, _, pathOf)),
      links = links.map(toLinkInfo(_, nodeIdOf)),
      warpStatus = extractWarpStatus(core, pathOf),
      isa = extractIsa(core, plugins)
    )
  }

  private def resolvePlugins(core: YavgCore): Seq[ResolvedPlugin] = {
    val stagePlugins = core.host
      .list[PipelineService]
      .filterNot(_.isInstanceOf[PipelineBuilderPlugin])
      .toSeq

    val usedNames = mutable.HashSet[String]()
    val nameOf = stagePlugins.map { p =>
      val raw = p match {
        case n: Nameable if n.isNamed && n.getName().nonEmpty => n.getName()
        case other => other.getClass.getSimpleName
      }
      p -> disambiguate(raw, usedNames)
    }.toMap

    val parentOf = mutable.Map[PipelineService, PipelineService]()
    for (parentSvc <- stagePlugins) {
      parentSvc match {
        case p: Plugin =>
          p.subservices.foreach {
            case child: PipelineService if nameOf.contains(child) =>
              parentOf(child) = parentSvc
            case _ =>
          }
        case _ =>
      }
    }

    def depthOf(p: PipelineService): Int = {
      var d = 0
      var cur = parentOf.get(p)
      val visited = mutable.HashSet[PipelineService](p)
      while (cur.isDefined && visited.add(cur.get)) {
        d += 1
        cur = parentOf.get(cur.get)
      }
      d
    }

    stagePlugins.map { p =>
      ResolvedPlugin(
        service = p,
        name = nameOf(p),
        parent = parentOf.get(p).map(nameOf),
        depth = depthOf(p)
      )
    }
  }

  private def resolveLinks(
      core: YavgCore,
      plugins: Seq[ResolvedPlugin]
  ): Seq[ResolvedLink] = {
    val seen = mutable.HashSet[Link]()
    val result = mutable.ArrayBuffer[ResolvedLink]()

    def addAll(links: Seq[Link], owner: Option[String]): Unit = {
      for (link <- links if seen.add(link)) {
        result += ResolvedLink(link, owner)
      }
    }

    // Innermost child plugins claim their internal links first
    for (rp <- plugins.sortBy(-_.depth)) {
      addAll(rp.service.getLinks(), Some(rp.name))
    }
    for (b <- core.host.list[PipelineBuilderPlugin]) {
      addAll(b.getLinks(), None)
    }
    result.toSeq
  }

  private def resolveNodes(
      plugins: Seq[ResolvedPlugin],
      links: Seq[ResolvedLink]
  ): Seq[ResolvedNode] = {
    val ordered = mutable.LinkedHashSet[Node]()
    for (rp <- plugins) {
      ordered ++= rp.service.headNodes
      ordered ++= rp.service.tailNodes
    }
    for (rl <- links) {
      ordered ++= rl.link.ups
      ordered ++= rl.link.downs
    }

    val ownerOf = mutable.Map[Node, String]()
    for (rp <- plugins.sortBy(-_.depth)) {
      for (n <- rp.service.headNodes ++ rp.service.tailNodes) {
        ownerOf.getOrElseUpdate(n, rp.name)
      }
    }
    for (rl <- links; owner <- rl.owner) {
      for (n <- rl.link.ups ++ rl.link.downs) {
        ownerOf.getOrElseUpdate(n, owner)
      }
    }

    val usedIds = mutable.HashSet[String]()
    ordered.toSeq.zipWithIndex.map { case (n, idx) =>
      val raw =
        if (n.isNamed && n.getName().nonEmpty) n.getName()
        else s"node_$idx"
      ResolvedNode(n, disambiguate(raw, usedIds), ownerOf.get(n))
    }
  }

  private def toCoreParams(cp: YavgCoreParam): CoreParams = CoreParams(
    warpNum = cp.warpNum,
    threadNumPerWarp = cp.threadNumPerWarp,
    xlen = cp.xlen,
    pcWidth = cp.pcWidth,
    instrWidth = cp.instrWidth,
    uuidWidth = cp.uuidWidth
  )

  private def toPluginInfo(
      rp: ResolvedPlugin,
      nodeIdOf: Node => String
  ): PluginInfo = PluginInfo(
    name = rp.name,
    className = rp.service.getClass.getSimpleName,
    parent = rp.parent,
    headNodes = rp.service.headNodes.map(nodeIdOf),
    tailNodes = rp.service.tailNodes.map(nodeIdOf)
  )

  private def toLinkInfo(
      rl: ResolvedLink,
      nodeIdOf: Node => String
  ): LinkInfo = LinkInfo(
    `type` = rl.link.getClass.getSimpleName,
    owner = rl.owner,
    ups = rl.link.ups.map(nodeIdOf).toSeq,
    downs = rl.link.downs.map(nodeIdOf).toSeq
  )

  private def toNodeInfo(
      cp: YavgCoreParam,
      rn: ResolvedNode,
      pathOf: Data => String
  ): NodeInfo = {
    val n = rn.node
    val trackedPayloads: Seq[(String, NamedType[_ <: Data])] = Seq(
      "pc" -> cp.pc,
      "warpId" -> cp.warpId,
      "threadMask" -> cp.threadMask,
      "instr" -> cp.instr,
      "uuid" -> cp.uuid
    )
    val payloads = ListMap.from(trackedPayloads.flatMap { case (k, tpe) =>
      val lookup = NamedTypeKey(tpe.asInstanceOf[NamedType[Data]], n.defaultKey)
      n.keyToData.get(lookup).flatMap(nonEmptyPath(_, pathOf)).map(k -> _)
    })

    NodeInfo(
      id = rn.id,
      owner = rn.owner,
      valid = n.ctrl.valid.flatMap(nonEmptyPath(_, pathOf)),
      ready = n.ctrl.ready.flatMap(nonEmptyPath(_, pathOf)),
      cancel = n.ctrl.cancel.flatMap(nonEmptyPath(_, pathOf)),
      payloads = payloads
    )
  }

  private def extractWarpStatus(
      core: YavgCore,
      pathOf: Data => String
  ): Option[WarpStatusInfo] =
    core.host.get[ScheduleService].map { sch =>
      val ws = sch.getWarpStatusIf
      WarpStatusInfo(
        activeWarps = nonEmptyPath(ws.activeWarps, pathOf),
        stalledWarps = nonEmptyPath(ws.stalledWarps, pathOf),
        warpPCs = ws.warpPCs.flatMap(nonEmptyPath(_, pathOf)).toSeq,
        activeThreads = ws.activeThreads.flatMap(nonEmptyPath(_, pathOf)).toSeq
      )
    }

  private def extractIsa(
      core: YavgCore,
      plugins: Seq[ResolvedPlugin]
  ): Seq[IsaEntry] = {
    val nameOf = plugins.map(rp => rp.service -> rp.name).toMap
    val seen = mutable.HashSet[String]()
    for {
      exec <- core.host.list[ExecutePlugin].toSeq
      unit = nameOf.getOrElse(exec, exec.getClass.getSimpleName)
      instr <- exec.instrs
      name = instr.getClass.getSimpleName
      if seen.add(name)
    } yield {
      val lit = instr.uop.key
      IsaEntry(
        name = name,
        unit = unit,
        mask = f"0x${lit.careAbout}%08x",
        value = f"0x${lit.value}%08x"
      )
    }
  }

  private def nonEmptyPath(
      d: Data,
      pathOf: Data => String
  ): Option[String] = {
    if (d == null || d.getBitsWidth <= 0) None
    else {
      val p = pathOf(d)
      if (p.isEmpty) None else Some(p)
    }
  }

  private def disambiguate(
      base: String,
      used: mutable.HashSet[String]
  ): String = {
    if (used.add(base)) base
    else {
      var idx = 1
      while (!used.add(s"${base}_$idx")) idx += 1
      s"${base}_$idx"
    }
  }
}
