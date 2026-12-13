package yavg.rtl.lib.plugin

import spinal.core._
import spinal.core.internals._
import spinal.core.sim.SpinalSimConfig

import scala.collection.mutable

/** Single-switch plugin-to-component hierarchy support.
  *
  * Enable via `SpinalConfig().withPluginHierarchy()` or
  * `SpinalSimConfig().withPluginHierarchy()`. When enabled:
  *   - Frontend: each [[FiberPlugin]] with `isolateComponent == true`
  *     elaborates its hardware inside a child [[PluginComponent]] (mirroring
  *     nested plugin parent/child structure), and
  *     [[yavg.rtl.lib.pipeline.HierarchicalBuilder]] builds each pipeline
  *     Link/Node inside its owning component.
  *   - Backend: [[PluginAutoBridgePhase]] runs after
  *     `PhaseNameNodesByReflection` and before `PhaseCheckHierarchy`,
  *     automatically creating LCA-routed input/output ports for cross-component
  *     reads and single-writer cross-component writes.
  */
object PluginHierarchy {

  private object AutoBridgePhaseInserter
      extends (mutable.ArrayBuffer[Phase] => Unit) {
    override def apply(phases: mutable.ArrayBuffer[Phase]): Unit = {
      val idx = phases.indexWhere(_.isInstanceOf[PhaseNameNodesByReflection])
      assert(
        idx >= 0,
        "PluginAutoBridgePhase requires PhaseNameNodesByReflection"
      )
      phases.insert(idx + 1, new PluginAutoBridgePhase())
    }
  }

  def isEnabled: Boolean = {
    val gd = GlobalData.get
    gd != null && gd.config.phasesInserters.contains(AutoBridgePhaseInserter)
  }

  implicit class SpinalConfigPluginHierarchyExt(val config: SpinalConfig)
      extends AnyVal {
    def withPluginHierarchy(): SpinalConfig = {
      if (!config.phasesInserters.contains(AutoBridgePhaseInserter)) {
        config.phasesInserters += AutoBridgePhaseInserter
      }
      config
    }
  }

  implicit class SpinalSimConfigPluginHierarchyExt(
      val simConfig: SpinalSimConfig
  ) extends AnyVal {
    def withPluginHierarchy(): SpinalSimConfig = {
      simConfig._spinalConfig.withPluginHierarchy()
      simConfig
    }
  }
}

/** Child component container instantiated for an isolated [[FiberPlugin]]. */
class PluginComponent(instName: String, defName: String) extends Component {
  private def sanitize(raw: String, fallback: String): String = {
    val cleaned =
      if (raw == null) ""
      else raw.replaceAll("[^A-Za-z0-9_]", "_").replaceAll("^_+|_+$", "")
    if (cleaned.nonEmpty) cleaned else fallback
  }

  val cleanDef = sanitize(defName, "PluginComponent")
  val baseName = sanitize(instName, "plugin")
  // Avoid case-insensitive collision with the global module definition name in
  // SpinalHDL's PhaseAllocateNames (which would otherwise append "_1").
  val finalInst =
    if (baseName.equalsIgnoreCase(cleanDef)) s"u_$baseName" else baseName

  // `noMerge = false` lets SpinalHDL deduplicate identical plugin instances
  // and disambiguate differing multi-core configs.
  setDefinitionName(cleanDef, noMerge = false)
  setName(finalInst)
}

/** Automatically creates LCA-routed input/output ports for cross-component
  * reads and single-writer cross-component writes before `PhaseCheckHierarchy`.
  */
class PluginAutoBridgePhase extends PhaseNetlist {

  override def impl(pc: PhaseContext): Unit = {
    // Snapshot existing statements per non-blackbox component before mutating
    // any dslBody so newly injected bridge statements are never re-processed.
    val stmtsByComp = mutable.LinkedHashMap[Component, Seq[Statement]]()
    pc.walkComponentsExceptBlackbox { c =>
      val buf = mutable.ArrayBuffer[Statement]()
      c.dslBody.walkStatements(s => buf += s)
      stmtsByComp(c) = buf.toSeq
    }

    // Unified LCA cache: sigAt((src, comp)) = BaseType carrying `src`'s value
    // that is legally readable inside `comp`.
    val sigAt = mutable.HashMap[(BaseType, Component), BaseType]()

    def safeName(bt: BaseType): String = {
      val raw = bt.getName()
      if (raw != null && raw.nonEmpty) raw else "sig"
    }

    def cloneSignal(bt: BaseType): BaseType = bt match {
      case bv: BitVector if bv.getWidthNoInferation < 0 =>
        bv match {
          case _: Bits => Bits()
          case _: UInt => UInt()
          case _: SInt => SInt()
          case other   => other.clone()
        }
      case other => other.clone()
    }

    val topPrefix = s"${pc.topLevel.getName()}_"

    def compNames(c: Component): Seq[String] = c match {
      case pc: PluginComponent => Seq(pc.getName(), pc.baseName).distinct
      case _                   => Seq(c.getName())
    }

    def cleanPortName(
        raw: String,
        comp: Component,
        dupCandidates: Seq[Component]
    ): String = {
      val afterTop = raw.lastIndexOf(topPrefix) match {
        case i if i >= 0 => raw.substring(i + topPrefix.length)
        case _           => raw
      }
      val dedup = dupCandidates.foldLeft(afterTop) { (acc, c) =>
        compNames(c).foldLeft(acc) { (cur, n) =>
          val p = s"${n}_"
          if (p.length > 1 && cur.startsWith(p + p)) cur.stripPrefix(p) else cur
        }
      }
      compNames(comp).foldLeft(dedup) { (cur, n) =>
        val selfPrefix = s"${n}_"
        if (
          selfPrefix.length > 1 && cur.startsWith(selfPrefix) &&
          cur.length > selfPrefix.length
        ) cur.stripPrefix(selfPrefix)
        else cur
      }
    }

    def isLegalRead(c: Component, bt: BaseType): Boolean = {
      val owner = bt.component
      if (owner == null || (owner eq c)) true
      else !bt.isDirectionLess && (owner.parent eq c)
    }

    def isLegalWrite(c: Component, bt: BaseType): Boolean = {
      val owner = bt.component
      if (owner == null || (owner eq c)) true
      else bt.isInputOrInOut && (owner.parent eq c)
    }

    /** Routes `src` (defined inside `src.component`) so it can be legally read
      * inside `dstComp`, creating & caching ports along the LCA path.
      */
    def bridgeRead(
        src: BaseType,
        dstComp: Component,
        baseName: String = null
    ): BaseType = {
      if (isLegalRead(dstComp, src)) return src
      sigAt.get((src, dstComp)).foreach(return _)

      val srcComp = src.component
      val rawName = if (baseName != null) baseName else safeName(src)

      var up = srcComp.parents(srcComp, List(srcComp))
      var down = dstComp.parents(dstComp, List(dstComp))
      assert(
        up.head eq down.head,
        s"Components ${srcComp.getName()} and ${dstComp.getName()} share no common ancestor"
      )
      while (up.nonEmpty && down.nonEmpty && (up.head eq down.head)) {
        up = up.tail
        down = down.tail
      }

      val dupCandidates = Seq(srcComp, dstComp)

      // 1. Lift `src` up to a signal legally readable inside the LCA.
      var curSig: BaseType = src
      for (comp <- up.reverse) {
        curSig = sigAt.getOrElseUpdate(
          (src, comp.parent), {
            if (isLegalRead(comp.parent, curSig)) {
              curSig
            } else {
              val portSuffix =
                cleanPortName(rawName, comp, dupCandidates :+ comp)
              comp.rework {
                val p = cloneSignal(src)
                p.asOutput()
                p.setWeakName(s"out_$portSuffix")
                p.assignFrom(curSig)
                p
              }
            }
          }
        )
      }

      // 2. Push `curSig` (readable in LCA) down into `dstComp`.
      for (comp <- down) {
        val parentVal = curSig
        curSig = sigAt.getOrElseUpdate(
          (src, comp), {
            val portSuffix =
              cleanPortName(rawName, comp, dupCandidates :+ comp)
            val inPort = comp.rework {
              val p = cloneSignal(src)
              p.asInput()
              p.setWeakName(s"in_$portSuffix")
              p
            }
            comp.parent.rework {
              inPort.assignFrom(parentVal)
            }
            inPort
          }
        )
      }

      curSig
    }

    // ------------------------------------------------------------------
    // Pass 1: Collect all writers per BaseType and bridge cross-component
    //         writes (requiring a unique writer component per BaseType).
    // ------------------------------------------------------------------
    val writersBySig =
      mutable.LinkedHashMap[BaseType, mutable.LinkedHashSet[Component]]()
    val crossWrites =
      mutable.LinkedHashMap[
        (BaseType, Component),
        mutable.ArrayBuffer[AssignmentStatement]
      ]()

    for ((c, stmts) <- stmtsByComp; s <- stmts) {
      s match {
        case _: InitialAssignmentStatement => // skipped by PhaseCheckHierarchy
        case a: AssignmentStatement =>
          val tgt = a.finalTarget
          if (tgt != null && tgt.component != null) {
            writersBySig
              .getOrElseUpdate(tgt, mutable.LinkedHashSet[Component]()) += c
            if (!isLegalWrite(c, tgt)) {
              crossWrites
                .getOrElseUpdate(
                  (tgt, c),
                  mutable.ArrayBuffer[AssignmentStatement]()
                ) += a
            }
          }
        case _ =>
      }
    }

    // Map each cross-written signal -> its local driver wire in writerComp so
    // any reader (in writerComp or a 3rd component) bridges directly from the
    // driver instead of taking a U-turn through sig.component.
    val sigToLocalDriver = mutable.HashMap[BaseType, BaseType]()
    val sigToBaseName = mutable.HashMap[BaseType, String]()

    for (((sig, writerComp), assignStmts) <- crossWrites) {
      val allWriters = writersBySig(sig)
      if (allWriters.size > 1) {
        val writerNames = allWriters.map(_.getPath()).mkString(", ")
        SpinalError(
          s"PluginAutoBridgePhase: signal '${sig.getRtlPath()}' is written by multiple components: [$writerNames]"
        )
      }
      if (sig.isReg) {
        SpinalError(
          s"PluginAutoBridgePhase: register '${sig.getRtlPath()}' cannot be directly written from component '${writerComp.getPath()}'"
        )
      }

      val origName = safeName(sig)
      val localSig = writerComp.rework {
        val w = cloneSignal(sig)
        w.setWeakName(s"drv_$origName")
        w
      }
      for (
        tag <- Seq(
          AllowPartialyAssignedTag,
          crossClockDomain,
          noCombinatorialLoopCheck
        )
      ) {
        if (sig.hasTag(tag)) localSig.addTag(tag)
      }
      sigToLocalDriver(sig) = localSig
      sigToBaseName(sig) = origName

      for (stmt <- assignStmts) {
        stmt.dlcRemove()
        if (stmt.target eq sig) {
          stmt.target = localSig
        } else {
          stmt.target.remapExpressions {
            case e if e eq sig => localSig
            case other         => other
          }
        }
        localSig.dlcAppend(stmt)
      }

      val ownerComp = sig.component
      val targetComp =
        if (sig.isInput) {
          if (ownerComp.parent == null) {
            SpinalError(
              s"PluginAutoBridgePhase: cannot drive top-level input '${sig.getRtlPath()}' from '${writerComp.getPath()}'"
            )
          }
          ownerComp.parent
        } else {
          ownerComp
        }
      val bridged = bridgeRead(localSig, targetComp, origName)
      targetComp.rework {
        sig.assignFrom(bridged)
      }
    }

    // ------------------------------------------------------------------
    // Pass 2: Bridge all cross-component reads (including AssertStatement
    //         messages, and guarding against cross-component MemPort reads).
    // ------------------------------------------------------------------
    def remapReadExpr(c: Component)(e: Expression): Expression = e match {
      case bt: BaseType if bt.component != null =>
        sigToLocalDriver.get(bt) match {
          case Some(driver) if (driver.component eq c) => driver
          case Some(driver) if !isLegalRead(c, bt) =>
            bridgeRead(driver, c, sigToBaseName(bt))
          case _ =>
            bridgeRead(bt, c)
        }
      case mp: MemPortStatement if mp.component != null && (mp.component ne c) =>
        SpinalError(
          s"PluginAutoBridgePhase: cross-component memory port read from '${c.getPath()}' to '${mp.component.getPath()}' is not supported"
        )
      case other => other
    }

    for ((c, stmts) <- stmtsByComp; s <- stmts) {
      val remapper = remapReadExpr(c) _
      s.walkRemapDrivingExpressions(remapper)
      s match {
        case a: AssertStatement if a.message.exists(_.isInstanceOf[Expression]) =>
          var changed = false
          val newMsg = a.message.map {
            case e: Expression =>
              val topMapped = remapper(e)
              if (topMapped ne e) {
                changed = true
                topMapped
              } else {
                e.walkRemapExpressions { sub =>
                  val mapped = remapper(sub)
                  if (mapped ne sub) changed = true
                  mapped
                }
                e
              }
            case other => other
          }
          if (changed) {
            val replacement = a.copy(message = newMsg)
            replacement.clockDomain = a.clockDomain
            a.foreachTag(t => replacement.addTag(t))
            a.insertNext(replacement)
            a.removeStatement()
          }
        case _ =>
      }
    }
  }
}
