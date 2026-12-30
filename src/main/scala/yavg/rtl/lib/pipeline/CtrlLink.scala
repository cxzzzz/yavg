package yavg.rtl.lib.pipeline

import scala.collection.mutable
import scala.language.reflectiveCalls

import spinal.core._
import spinal.lib.{Event, Flow, NoData, Stream, traversableOnceBoolPimped}
import spinal.lib.misc.pipeline.{CtrlApi, Node}

import yavg.rtl.lib.{FlowSink, PortPut, SinkPut, StreamSink, StreamSinkPort}

/** Shared channel-handshake primitives (`get` / `put`) mixed into both `CtrlLink.Area` and `CtrlArea`. */
trait CtrlOps {
  protected def ctrlTarget: CtrlLink

  def get[T <: Data](in: Stream[T]): T = ctrlTarget.get(in)
  def get[T <: Data](in: Stream[T], cond: Bool): T = ctrlTarget.get(in, cond)
  def get[T <: Data](in: Stream[T], synchronous: Boolean): T = ctrlTarget.get(in, synchronous)
  def get[T <: Data](in: Stream[T], cond: Bool, synchronous: Boolean): T = ctrlTarget.get(in, cond, synchronous)
  def get[T <: Data](in: Flow[T]): T = ctrlTarget.get(in)
  def get[T <: Data](in: Flow[T], cond: Bool): T = ctrlTarget.get(in, cond)
  def get[T <: Data](sink: FlowSink[T]): T = ctrlTarget.get(sink)
  def get[T <: Data](sink: FlowSink[T], cond: Bool): T = ctrlTarget.get(sink, cond)
  def get[T <: Data](sink: StreamSink[T]): T = ctrlTarget.get(sink)
  def get[T <: Data](sink: StreamSink[T], cond: Bool): T = ctrlTarget.get(sink, cond)
  def get[T <: Data](sink: StreamSink[T], synchronous: Boolean): T = ctrlTarget.get(sink, synchronous)
  def get[T <: Data](sink: StreamSink[T], cond: Bool, synchronous: Boolean): T = ctrlTarget.get(sink, cond, synchronous)

  def put[T <: Data](sink: FlowSink[T]): SinkPut[T, Flow[T]] = ctrlTarget.put(sink)
  def put[T <: Data](sink: FlowSink[T], cond: Bool): SinkPut[T, Flow[T]] = ctrlTarget.put(sink, cond)
  def put[T <: Data](sink: StreamSinkPort[T]): SinkPut[T, Stream[T]] = ctrlTarget.put(sink)
  def put[T <: Data](sink: StreamSinkPort[T], cond: Bool): SinkPut[T, Stream[T]] = ctrlTarget.put(sink, cond)
  def put[T <: Data](sink: StreamSinkPort[T], synchronous: Boolean): SinkPut[T, Stream[T]] =
    ctrlTarget.put(sink, synchronous)
  def put[T <: Data](sink: StreamSinkPort[T], cond: Bool, synchronous: Boolean): SinkPut[T, Stream[T]] =
    ctrlTarget.put(sink, cond, synchronous)
  def put[T <: Data](flow: Flow[T]): PortPut[T, Flow[T]] = ctrlTarget.put(flow)
  def put[T <: Data](flow: Flow[T], cond: Bool): PortPut[T, Flow[T]] = ctrlTarget.put(flow, cond)
  def put[T <: Data](stream: Stream[T]): PortPut[T, Stream[T]] = ctrlTarget.put(stream)
  def put[T <: Data](stream: Stream[T], cond: Bool): PortPut[T, Stream[T]] = ctrlTarget.put(stream, cond)
  def put[T <: Data](stream: Stream[T], synchronous: Boolean): PortPut[T, Stream[T]] =
    ctrlTarget.put(stream, synchronous)
  def put[T <: Data](stream: Stream[T], cond: Bool, synchronous: Boolean): PortPut[T, Stream[T]] =
    ctrlTarget.put(stream, cond, synchronous)
}

class CtrlLink(up: Node, down: Node)
    extends spinal.lib.misc.pipeline.CtrlLink(up, down) {

  override def getCtrl: CtrlLink = this

  class Area(override val defaultKey: Any) extends spinal.core.Area with CtrlApi with CtrlOps {
    def this() = this(null)
    override def getCtrl: CtrlLink = CtrlLink.this
    protected override def ctrlTarget: CtrlLink = CtrlLink.this
  }

  private val buildTasks = mutable.ArrayBuffer[() => Unit]()
  private val inputHalts = mutable.ArrayBuffer[Bool]()

  private def anyInputHalt: Bool =
    if (inputHalts.isEmpty) False else inputHalts.orR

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

  // Returned Event must be connected outside when/switch; synchronous=true requires ready not to depend on valid.
  private def makePutEvent(cond: Bool, synchronous: Boolean): Event = {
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
        ret.valid := isValid && canAct && !fired && !anyInputHalt
        selfHalt := canAct && !fired && !ret.ready
        fired
          .setWhen(ret.fire)
          .clearWhen(up.isMoving || down.isMoving || up.isCancel)
      }
    }
    ret
  }

  def get[T <: Data](in: Stream[T]): T = get(in, True, true)
  def get[T <: Data](in: Stream[T], cond: Bool): T = get(in, cond, true)
  def get[T <: Data](in: Stream[T], synchronous: Boolean): T = get(in, True, synchronous)
  def get[T <: Data](in: Stream[T], cond: Bool, synchronous: Boolean): T = {
    val active = cond && ConditionalContext.isTrue
    val selfHalt = registerSideHalt()
    inputHalts += selfHalt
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

  def get[T <: Data](in: Flow[T]): T = get(in, True)
  def get[T <: Data](in: Flow[T], cond: Bool): T = {
    val active = cond && ConditionalContext.isTrue
    haltWhen(cond && !in.valid)
    inputHalts += (active && !in.valid)
    buildTasks += { () =>
      assert(
        !(in.valid && active && !down.isFiring),
        s"CtrlLink ${this.getName()} dropped Flow input while blocked"
      )
    }
    in.payload
  }

  def get[T <: Data](sink: FlowSink[T]): T = get(sink.flow)
  def get[T <: Data](sink: FlowSink[T], cond: Bool): T = get(sink.flow, cond)
  def get[T <: Data](sink: StreamSink[T]): T = get(sink.stream)
  def get[T <: Data](sink: StreamSink[T], cond: Bool): T = get(sink.stream, cond)
  def get[T <: Data](sink: StreamSink[T], synchronous: Boolean): T = get(sink.stream, synchronous)
  def get[T <: Data](sink: StreamSink[T], cond: Bool, synchronous: Boolean): T =
    get(sink.stream, cond, synchronous)

  def put[T <: Data](sink: FlowSink[T]): SinkPut[T, Flow[T]] = put(sink, True)
  def put[T <: Data](sink: FlowSink[T], cond: Bool): SinkPut[T, Flow[T]] =
    sink.put(down.isFiring && cond)

  // SpinalHDL StreamArbiter (portCount > 1) has ready depending on valid;
  // use synchronous = false when the sink may have 2+ callers to avoid combinational loops.
  def put[T <: Data](sink: StreamSinkPort[T]): SinkPut[T, Stream[T]] = put(sink, True, false)
  def put[T <: Data](sink: StreamSinkPort[T], cond: Bool): SinkPut[T, Stream[T]] = put(sink, cond, false)
  def put[T <: Data](sink: StreamSinkPort[T], synchronous: Boolean): SinkPut[T, Stream[T]] =
    put(sink, True, synchronous)
  def put[T <: Data](sink: StreamSinkPort[T], cond: Bool, synchronous: Boolean): SinkPut[T, Stream[T]] =
    sink.driveFrom(makePutEvent(cond, synchronous))

  // Thin stateless helpers for driving master Flow/Stream outputs (caller owns explicit setIdle() in branches).
  def put[T <: Data](flow: Flow[T]): PortPut[T, Flow[T]] = put(flow, True)
  def put[T <: Data](flow: Flow[T], cond: Bool): PortPut[T, Flow[T]] =
    new PortPut(assign => {
      when(down.isFiring && cond) {
        flow.valid := True
        assign(flow.payload)
      }
      flow
    })

  def put[T <: Data](stream: Stream[T]): PortPut[T, Stream[T]] = put(stream, True, false)
  def put[T <: Data](stream: Stream[T], cond: Bool): PortPut[T, Stream[T]] = put(stream, cond, false)
  def put[T <: Data](stream: Stream[T], synchronous: Boolean): PortPut[T, Stream[T]] =
    put(stream, True, synchronous)
  def put[T <: Data](stream: Stream[T], cond: Bool, synchronous: Boolean): PortPut[T, Stream[T]] =
    new PortPut(assign => {
      val evt = makePutEvent(cond, synchronous)
      stream.valid := evt.valid
      assign(stream.payload)
      component.rework {
        evt.ready := stream.ready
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
