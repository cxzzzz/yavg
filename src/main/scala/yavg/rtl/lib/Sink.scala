package yavg.rtl.lib

import scala.Dynamic
import scala.collection.mutable

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib._

sealed trait SinkCallable[T <: Data, Port] extends Dynamic {
  protected def invoke(assign: T => Unit): Port

  def applyDynamic(name: "apply")(assign: T => Unit): Port = invoke(assign)

  def applyDynamicNamed(name: "apply")(args: (String, Data)*): Port =
    invoke(BundleAssign.applyFields(_, args, requireAll = true))
}

final class SinkCall[T <: Data, Port] private[lib] (
    owner: Area,
    collector: SinkCollector[_],
    run: (T => Unit) => Port
) extends SinkCallable[T, Port] {
  private var invoked = false
  collector.addPendingCall()

  protected override def invoke(assign: T => Unit): Port = {
    assert(!invoked, s"SinkCall on '${owner.getName()}' cannot be invoked twice")
    invoked = true
    collector.completePendingCall()
    run(assign)
  }
}

final class PortCall[T <: Data, Port] private[lib] (run: (T => Unit) => Port)
    extends SinkCallable[T, Port] {
  protected override def invoke(assign: T => Unit): Port = run(assign)
}

private class SinkCollector[Port <: Data](owner: Area)(merge: Seq[Port] => Unit) {
  private val ownerComponent = Component.current
  private val ownerClockDomain = ClockDomain.current
  private var merged = false
  private var pendingCalls = 0
  private val inputs = mutable.ArrayBuffer[Port]()

  Fiber.patch {
    assert(
      pendingCalls == 0,
      s"${owner.getClass.getSimpleName} '${owner.getName()}' has $pendingCalls uninvoked call(s)"
    )
    ownerComponent.rework {
      merged = true
      if (ownerClockDomain != null) ownerClockDomain.on(merge(inputs.toSeq))
      else merge(inputs.toSeq)
    }
  }

  def checkOpen(): Unit =
    assert(
      !merged,
      s"${owner.getClass.getSimpleName} '${owner.getName()}' cannot register inputs after Fiber.patch"
    )

  def addPendingCall(): Unit = {
    checkOpen()
    pendingCalls += 1
  }

  def completePendingCall(): Unit = pendingCalls -= 1

  def nextInputName(): String = s"in_${inputs.size}"

  def register(req: Port): Port = {
    inputs += req
    req
  }
}


/** Multi-source never-backpressured sink.
  *
  * Merges 0 inputs to idle, 1 input directly, and 2+ inputs via `MuxOH` with a
  * mutual-exclusion assertion (`CountOne(valids) <= 1`).
  */
class FlowSink[T <: Data](val dataType: HardType[T]) extends Area with SinkCallable[T, Flow[T]] {
  val flow: Flow[T] = Flow(dataType)

  private val collector = new SinkCollector[Flow[T]](this)(buildMerge)

  private def callImpl(cond: Bool, assign: T => Unit): Flow[T] = {
    collector.checkOpen()
    val name = collector.nextInputName()
    val req = Component.current.dslBody.onHead {
      val f = Flow(dataType).setCompositeName(this, name, true)
      f.valid := False
      f.payload.assignDontCare()
      f
    }
    when(cond) {
      val payload = dataType().setCompositeName(req, "arg", true)
      assign(payload)
      req.valid := True
      req.payload := payload
    }
    collector.register(req)
  }

  protected override def invoke(assign: T => Unit): Flow[T] = callImpl(True, assign)

  def call(assign: T => Unit): Flow[T] = callImpl(True, assign)

  def call(cond: Bool): SinkCall[T, Flow[T]] = new SinkCall(this, collector, callImpl(cond, _))

  def driveFrom(src: Flow[_]): SinkCall[T, Flow[T]] = call(src.valid)

  def translateFrom[U <: Data](src: Flow[U])(assign: (T, U) => Unit): Flow[T] =
    callImpl(src.valid, dst => assign(dst, src.payload))

  def <<(in: Flow[T]): Flow[T] =
    callImpl(in.valid, _ := in.payload)

  def onFire(body: T => Unit): Unit = when(flow.fire) { body(flow.payload) }

  private def buildMerge(inputs: Seq[Flow[T]]): Unit = inputs.size match {
    case 0 =>
      flow.setIdle()
    case 1 =>
      flow << inputs.head
    case _ =>
      val valids = inputs.map(_.valid).asBits()
      assert(
        CountOne(valids) <= 1,
        s"FlowSink '${this.getName()}' received simultaneous valid inputs"
      )
      flow.valid := valids.orR
      flow.payload := MuxOH(valids, inputs.map(_.payload))
  }
}

object FlowSink {
  def apply[T <: Data](dataType: HardType[T]): FlowSink[T] = new FlowSink(dataType)
}


/** Multi-source backpressured sink.
  *
  * Merges 0 inputs to idle, 1 input directly (zero arbitration, keeping `ready`
  * independent of `valid`), and 2+ inputs via the supplied `StreamArbiterFactory`.
  */
class StreamSink[T <: Data](
    val dataType: HardType[T],
    val arbiter: StreamArbiterFactory = StreamArbiterFactory().lowerFirst
) extends Area with SinkCallable[T, Stream[T]] {
  val stream: Stream[T] = Stream(dataType)

  private val collector = new SinkCollector[Stream[T]](this)(buildMerge)

  private def callImpl(cond: Bool, assign: T => Unit): Stream[T] = {
    collector.checkOpen()
    val name = collector.nextInputName()
    val req = Component.current.dslBody.onHead {
      val s = Stream(dataType).setCompositeName(this, name, true)
      s.valid := False
      s.payload.assignDontCare()
      s
    }
    when(cond) {
      val payload = dataType().setCompositeName(req, "arg", true)
      assign(payload)
      req.valid := True
      req.payload := payload
    }
    collector.register(req)
  }

  private def driveFromImpl(src: Stream[_], assign: T => Unit): Stream[T] = {
    collector.checkOpen()
    val name = collector.nextInputName()
    val inConditional = DslScopeStack.get != Component.current.dslBody
    val req = Component.current.dslBody.onHead {
      val s = Stream(dataType).setCompositeName(this, name, true)
      if (inConditional) {
        s.valid := False
        s.payload.assignDontCare()
      }
      s
    }
    val payload = dataType().setCompositeName(req, "arg", true)
    assign(payload)
    if (inConditional) {
      val gate = Component.current.dslBody.onHead {
        val b = Bool().setCompositeName(req, "en", true)
        b := False
        b
      }
      gate := True
      req.valid := src.valid
      req.payload := payload
      Component.current.rework {
        src.ready := gate && req.ready
      }
    } else {
      req.valid := src.valid
      req.payload := payload
      src.ready := req.ready
    }
    collector.register(req)
  }

  protected override def invoke(assign: T => Unit): Stream[T] = callImpl(True, assign)

  def call(assign: T => Unit): Stream[T] = callImpl(True, assign)

  def call(cond: Bool): SinkCall[T, Stream[T]] = new SinkCall(this, collector, callImpl(cond, _))

  /** Connects an upstream `Stream`/`Event` to this sink and populates the payload.
    *
    * Inside `when`/`switch`, behaves like `src.continueWhen(enclosing)`: `src` is
    * stalled (`ready = False`) when the enclosing condition is false. Callers must
    * not deassert the enclosing condition while `valid && !ready`.
    */
  def driveFrom(src: Stream[_]): SinkCall[T, Stream[T]] =
    new SinkCall(this, collector, driveFromImpl(src, _))

  def translateFrom[U <: Data](src: Stream[U])(assign: (T, U) => Unit): Stream[T] =
    driveFromImpl(src, dst => assign(dst, src.payload))

  def <<(in: Stream[T]): Stream[T] =
    driveFromImpl(in, _ := in.payload)

  /** Marks the consumer as always-ready (e.g. an SRAM write port arbitrated across multiple callers). */
  def freeRun(): this.type = {
    stream.freeRun()
    this
  }

  /** Registers handshake side effects without implicitly driving `stream.ready`. */
  def onFire(body: T => Unit): Unit = when(stream.fire) { body(stream.payload) }

  private def buildMerge(inputs: Seq[Stream[T]]): Unit = inputs.size match {
    case 0 =>
      stream.setIdle()
    case 1 =>
      stream << inputs.head
    case _ =>
      val arb = arbiter.build(dataType, inputs.size)
      arb.setCompositeName(this, "arbiter", true)
      inputs.lazyZip(arb.io.inputs).foreach(_ >> _)
      stream << arb.io.output
  }
}

object StreamSink {
  def apply[T <: Data](
      dataType: HardType[T],
      arbiter: StreamArbiterFactory = StreamArbiterFactory().lowerFirst
  ): StreamSink[T] = new StreamSink(dataType, arbiter)
}
