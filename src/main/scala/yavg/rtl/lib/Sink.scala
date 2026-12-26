package yavg.rtl.lib

import scala.Dynamic
import scala.collection.mutable

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib._

sealed trait SinkPuttable[T <: Data, Port] extends Dynamic {
  protected def invoke(assign: T => Unit): Port

  def applyDynamic(name: "apply")(assign: T => Unit): Port = invoke(assign)

  def applyDynamicNamed(name: "apply")(args: (String, Data)*): Port =
    invoke(BundleAssign.applyFields(_, args, requireAll = true))
}

final class SinkPut[T <: Data, Port] private[lib] (
    owner: Area,
    collector: SinkCollector[_],
    run: (T => Unit) => Port
) extends SinkPuttable[T, Port] {
  private var invoked = false
  collector.addPendingPut()

  protected override def invoke(assign: T => Unit): Port = {
    assert(!invoked, s"SinkPut on '${owner.getName()}' cannot be invoked twice")
    invoked = true
    collector.completePendingPut()
    run(assign)
  }
}

final class PortPut[T <: Data, Port] private[lib] (run: (T => Unit) => Port)
    extends SinkPuttable[T, Port] {
  protected override def invoke(assign: T => Unit): Port = run(assign)
}

private class SinkCollector[Port <: Data](owner: Area)(merge: Seq[Port] => Unit) {
  private val ownerComponent = Component.current
  private val ownerClockDomain = ClockDomain.current
  private var merged = false
  private var pendingPuts = 0
  private val inputs = mutable.ArrayBuffer[Port]()

  Fiber.patch {
    assert(
      pendingPuts == 0,
      s"${owner.getClass.getSimpleName} '${owner.getName()}' has $pendingPuts uninvoked put(s)"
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

  def addPendingPut(): Unit = {
    checkOpen()
    pendingPuts += 1
  }

  def completePendingPut(): Unit = pendingPuts -= 1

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
class FlowSink[T <: Data](val dataType: HardType[T]) extends Area with SinkPuttable[T, Flow[T]] {
  val flow: Flow[T] = Flow(dataType)

  private val collector = new SinkCollector[Flow[T]](this)(buildMerge)

  private def putImpl(cond: Bool, assign: T => Unit): Flow[T] = {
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

  protected override def invoke(assign: T => Unit): Flow[T] = putImpl(True, assign)

  def put(assign: T => Unit): Flow[T] = putImpl(True, assign)

  def put(cond: Bool): SinkPut[T, Flow[T]] = new SinkPut(this, collector, putImpl(cond, _))

  def driveFrom(src: Flow[_]): SinkPut[T, Flow[T]] = put(src.valid)

  def translateFrom[U <: Data](src: Flow[U])(assign: (T, U) => Unit): Flow[T] =
    putImpl(src.valid, dst => assign(dst, src.payload))

  def <<(in: Flow[T]): Flow[T] =
    putImpl(in.valid, _ := in.payload)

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
) extends Area with SinkPuttable[T, Stream[T]] {
  val stream: Stream[T] = Stream(dataType)

  private val collector = new SinkCollector[Stream[T]](this)(buildMerge)

  private def putImpl(cond: Bool, assign: T => Unit): Stream[T] = {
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

  protected override def invoke(assign: T => Unit): Stream[T] = putImpl(True, assign)

  def put(assign: T => Unit): Stream[T] = putImpl(True, assign)

  def put(cond: Bool): SinkPut[T, Stream[T]] = new SinkPut(this, collector, putImpl(cond, _))

  /** Connects an upstream `Stream`/`Event` to this sink and populates the payload.
    *
    * Inside `when`/`switch`, behaves like `src.continueWhen(enclosing)`: `src` is
    * stalled (`ready = False`) when the enclosing condition is false. Callers must
    * not deassert the enclosing condition while `valid && !ready`.
    */
  def driveFrom(src: Stream[_]): SinkPut[T, Stream[T]] =
    new SinkPut(this, collector, driveFromImpl(src, _))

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
