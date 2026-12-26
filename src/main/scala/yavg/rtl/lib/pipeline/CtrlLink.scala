package yavg.rtl.lib.pipeline

import scala.collection.mutable
import scala.language.reflectiveCalls

import spinal.core._
import spinal.lib.{Flow, NoData, Stream, traversableOnceBoolPimped}
import spinal.lib.misc.pipeline.{CtrlApi, Node}

import yavg.rtl.lib.{FlowSink, PortCall, SinkCall, StreamSink}

class CtrlLink(up: Node, down: Node)
    extends spinal.lib.misc.pipeline.CtrlLink(up, down) {

  override def getCtrl: CtrlLink = this

  class Area(override val defaultKey: Any) extends spinal.core.Area with CtrlApi {
    def this() = this(null)
    override def getCtrl: CtrlLink = CtrlLink.this

    def forkStream(cond: Bool, synchronous: Boolean): Stream[NoData] = CtrlLink.this.forkStream(cond, synchronous)
    def forkStream(): Stream[NoData] = CtrlLink.this.forkStream()
    def forkStream(synchronous: Boolean): Stream[NoData] = CtrlLink.this.forkStream(synchronous)
    def forkStream(cond: Bool): Stream[NoData] = CtrlLink.this.forkStream(cond)
    def joinStream[T <: Data](in: Stream[T], cond: Bool = True, synchronous: Boolean = true): T =
      CtrlLink.this.joinStream(in, cond, synchronous)
    def call[T <: Data](sink: FlowSink[T]): SinkCall[T, Flow[T]] = CtrlLink.this.call(sink)
    def call[T <: Data](sink: FlowSink[T], cond: Bool): SinkCall[T, Flow[T]] = CtrlLink.this.call(sink, cond)
    def call[T <: Data](sink: StreamSink[T]): SinkCall[T, Stream[T]] = CtrlLink.this.call(sink)
    def call[T <: Data](sink: StreamSink[T], cond: Bool): SinkCall[T, Stream[T]] = CtrlLink.this.call(sink, cond)
    def call[T <: Data](sink: StreamSink[T], synchronous: Boolean): SinkCall[T, Stream[T]] =
      CtrlLink.this.call(sink, synchronous)
    def call[T <: Data](sink: StreamSink[T], cond: Bool, synchronous: Boolean): SinkCall[T, Stream[T]] =
      CtrlLink.this.call(sink, cond, synchronous)
    def call[T <: Data](flow: Flow[T]): PortCall[T, Flow[T]] = CtrlLink.this.call(flow)
    def call[T <: Data](flow: Flow[T], cond: Bool): PortCall[T, Flow[T]] = CtrlLink.this.call(flow, cond)
    def call[T <: Data](stream: Stream[T]): PortCall[T, Stream[T]] = CtrlLink.this.call(stream)
    def call[T <: Data](stream: Stream[T], cond: Bool): PortCall[T, Stream[T]] = CtrlLink.this.call(stream, cond)
    def call[T <: Data](stream: Stream[T], synchronous: Boolean): PortCall[T, Stream[T]] =
      CtrlLink.this.call(stream, synchronous)
    def call[T <: Data](stream: Stream[T], cond: Bool, synchronous: Boolean): PortCall[T, Stream[T]] =
      CtrlLink.this.call(stream, cond, synchronous)
  }

  private val buildTasks = mutable.ArrayBuffer[() => Unit]()

  private def registerSideHalt(): Bool = {
    val req = component.rework { Bool().setCompositeName(this, "sideHalt", true) }
    requests.halts += req
    req
  }

  private def anyTerminate: Bool = {
    val terms = requests.terminates
    if (terms.isEmpty) False else terms.orR
  }

  private def assertNoIgnoreReadyOverlap(canAct: Bool): Unit = {
    if (requests.ignoresReady.nonEmpty) {
      assert(
        !(up.isValid && canAct && requests.ignoresReady.orR),
        s"CtrlLink ${this.getName()} side-channel stream active while ignoreReadyWhen is asserted"
      )
    }
  }

  private def otherDownReady(excludeHalt: Bool): Bool = {
    val otherHalts = requests.halts.filter(_ ne excludeHalt)
    val anyOtherHalt = if (otherHalts.isEmpty) False else otherHalts.orR
    up.isValid && down.isReady && !anyOtherHalt
  }

  // Returned Stream must be connected outside when/switch; synchronous=true requires ready not to depend on valid.
  def forkStream(cond: Bool, synchronous: Boolean): Stream[NoData] = {
    val active = cond && ConditionalContext.isTrue
    val ret = component.rework { Stream(NoData()) }
    val selfHalt = registerSideHalt()
    buildTasks += { () =>
      val canAct = active && !anyTerminate && !up.isCancel
      assertNoIgnoreReadyOverlap(canAct)
      if (synchronous) {
        ret.valid := canAct && otherDownReady(selfHalt)
        selfHalt := canAct && !ret.ready
      } else {
        val fired = RegInit(False).setCompositeName(ret, "fired", true)
        ret.valid := isValid && canAct && !fired
        selfHalt := canAct && !fired && !ret.ready
        fired
          .setWhen(ret.fire)
          .clearWhen(up.isMoving || down.isMoving || up.isCancel)
      }
    }
    ret
  }

  def forkStream(): Stream[NoData] = forkStream(True, synchronous = false)
  def forkStream(synchronous: Boolean): Stream[NoData] = forkStream(True, synchronous)
  def forkStream(cond: Bool): Stream[NoData] = forkStream(cond, synchronous = false)

  def joinStream[T <: Data](
      in: Stream[T],
      cond: Bool = True,
      synchronous: Boolean = true
  ): T = {
    val active = cond && ConditionalContext.isTrue
    val selfHalt = registerSideHalt()
    if (synchronous) {
      buildTasks += { () =>
        val canAct = active && !anyTerminate && !up.isCancel
        assertNoIgnoreReadyOverlap(canAct)
        in.ready := canAct && otherDownReady(selfHalt)
        selfHalt := canAct && !in.valid
      }
      in.payload
    } else {
      val out = component.rework { cloneOf(in.payload) }
      buildTasks += { () =>
        val canAct = active && !anyTerminate && !up.isCancel
        assertNoIgnoreReadyOverlap(canAct)
        val fetched = RegInit(False).setCompositeName(in, "fetched", true)
        val savedPayload =
          Reg(cloneOf(in.payload)).setCompositeName(in, "savedPayload", true)
        in.ready := isValid && canAct && !fetched
        when(in.fire) {
          savedPayload := in.payload
        }
        fetched
          .setWhen(in.fire)
          .clearWhen(up.isMoving || down.isMoving || up.isCancel)
        selfHalt := canAct && !fetched && !in.valid
        out := Mux(fetched, savedPayload, in.payload)
      }
      out
    }
  }

  def call[T <: Data](sink: FlowSink[T]): SinkCall[T, Flow[T]] = call(sink, True)

  def call[T <: Data](sink: FlowSink[T], cond: Bool): SinkCall[T, Flow[T]] =
    sink.call(down.isFiring && cond)

  // SpinalHDL StreamArbiter (portCount > 1) has ready depending on valid;
  // use synchronous = false when the sink may have 2+ callers to avoid combinational loops.
  def call[T <: Data](sink: StreamSink[T]): SinkCall[T, Stream[T]] = call(sink, True, false)
  def call[T <: Data](sink: StreamSink[T], cond: Bool): SinkCall[T, Stream[T]] = call(sink, cond, false)
  def call[T <: Data](sink: StreamSink[T], synchronous: Boolean): SinkCall[T, Stream[T]] =
    call(sink, True, synchronous)
  def call[T <: Data](sink: StreamSink[T], cond: Bool, synchronous: Boolean): SinkCall[T, Stream[T]] =
    sink.driveFrom(forkStream(cond, synchronous))

  // Thin stateless helpers for driving master Flow/Stream outputs (caller owns explicit setIdle()).
  def call[T <: Data](flow: Flow[T]): PortCall[T, Flow[T]] = call(flow, True)
  def call[T <: Data](flow: Flow[T], cond: Bool): PortCall[T, Flow[T]] =
    new PortCall(assign => {
      when(down.isFiring && cond) {
        flow.valid := True
        assign(flow.payload)
      }
      flow
    })

  def call[T <: Data](stream: Stream[T]): PortCall[T, Stream[T]] = call(stream, True, false)
  def call[T <: Data](stream: Stream[T], cond: Bool): PortCall[T, Stream[T]] = call(stream, cond, false)
  def call[T <: Data](stream: Stream[T], synchronous: Boolean): PortCall[T, Stream[T]] =
    call(stream, True, synchronous)
  def call[T <: Data](stream: Stream[T], cond: Bool, synchronous: Boolean): PortCall[T, Stream[T]] =
    new PortCall(assign => {
      val forked = forkStream(cond, synchronous)
      stream.valid := forked.valid
      assign(stream.payload)
      component.rework {
        forked.ready := stream.ready
      }
      stream
    })

  override def build(): Unit = {
    super.build()
    buildTasks.foreach(_())
  }
}

object CtrlLink {
  def apply(up: Node, down: Node): CtrlLink = new CtrlLink(up, down)
  def apply(): CtrlLink = new CtrlLink(Node(), Node())
}
