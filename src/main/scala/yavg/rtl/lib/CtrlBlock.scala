package yavg.rtl.lib

import spinal.core._
import spinal.idslplugin.PostInitCallback
import spinal.lib.fsm.{State, StateCompletionTrait, StateMachineAccessor}
import spinal.lib.misc.pipeline.Builder

import yavg.rtl.lib.pipeline.{CtrlLink, CtrlOps}

private[lib] trait CtrlBlock extends CtrlOps with PostInitCallback {
  protected val ctrl: CtrlLink = CtrlLink()
  protected override def ctrlTarget: CtrlLink = ctrl

  val isFiring: Bool = ctrl.down.isFiring
  def haltWhen(cond: Bool): Unit = ctrl.haltWhen(cond)
  def haltIt(): Unit = ctrl.haltIt()

  ctrl.down.ready := True

  override def postInitCallback(): this.type = {
    Builder(ctrl)
    this
  }
}

/** Self-contained single-cycle guarded atomic control block built on `CtrlLink` and `PostInitCallback`.
  *
  * Automatically runs `Builder` at the end of `new CtrlArea { ... }` so event-driven engines can
  * coordinate `get`/`put`/`haltWhen`/`isFiring` without pipeline node or builder boilerplate.
  */
class CtrlArea extends Area with CtrlBlock {
  ctrl.up.valid := True
}

/** `StateMachine` state with `CtrlOps` (`get`/`put`/`haltWhen`/`isFiring`) active only while the
  * state is active; fires `whenCompleted` callbacks on `isFiring` (safe for `goto`).
  */
class CtrlState(implicit stateMachineAccessor: StateMachineAccessor)
    extends State
    with StateCompletionTrait
    with CtrlBlock {
  ctrl.up.valid := stateMachineAccessor.isActive(this)

  whenIsActive {
    when(isFiring) {
      doWhenCompletedTasks()
    }
  }
}
