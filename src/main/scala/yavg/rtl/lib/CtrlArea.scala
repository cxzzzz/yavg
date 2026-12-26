package yavg.rtl.lib

import spinal.core._
import spinal.idslplugin.PostInitCallback
import spinal.lib.misc.pipeline.Builder

import yavg.rtl.lib.pipeline.{CtrlLink, CtrlOps}

/** Self-contained single-cycle guarded atomic control block built on `CtrlLink` and `PostInitCallback`.
  *
  * Automatically runs `Builder` at the end of `new CtrlArea { ... }` so event-driven engines can
  * coordinate `get`/`put`/`haltWhen`/`isFiring` without pipeline node or builder boilerplate.
  */
class CtrlArea extends Area with CtrlOps with PostInitCallback {
  private val ctrl = CtrlLink()
  protected override def ctrlTarget: CtrlLink = ctrl

  val isFiring: Bool = ctrl.down.isFiring
  def haltWhen(cond: Bool): Unit = ctrl.haltWhen(cond)
  def haltIt(): Unit = ctrl.haltIt()

  ctrl.up.valid := True
  ctrl.down.ready := True

  override def postInitCallback(): this.type = {
    Builder(ctrl)
    this
  }
}
