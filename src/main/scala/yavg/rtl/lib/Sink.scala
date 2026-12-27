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

private class SinkCollector[Entry](owner: Area)(merge: Seq[Entry] => Unit) {
  private val ownerComponent = Component.current
  private val ownerClockDomain = ClockDomain.current
  private var merged = false
  private var pendingPuts = 0
  private val inputs = mutable.ArrayBuffer[Entry]()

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

  def register(req: Entry): Entry = {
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


/** Producer-side handle into a `StreamSink` bound to a specific arbitration priority. */
sealed trait StreamSinkPort[T <: Data] extends SinkPuttable[T, Stream[T]] {
  protected def owner: StreamSink[T]
  protected def priority: Int

  protected override def invoke(assign: T => Unit): Stream[T] =
    owner.putImpl(True, priority, assign)

  def put(assign: T => Unit): Stream[T] =
    owner.putImpl(True, priority, assign)

  def put(cond: Bool): SinkPut[T, Stream[T]] =
    new SinkPut(owner, owner.collector, owner.putImpl(cond, priority, _))

  /** Connects an upstream `Stream`/`Event` to this sink and populates the payload.
    *
    * Inside `when`/`switch`, behaves like `src.continueWhen(enclosing)`: `src` is
    * stalled (`ready = False`) when the enclosing condition is false. Callers must
    * not deassert the enclosing condition while `valid && !ready`.
    */
  def driveFrom(src: Stream[_]): SinkPut[T, Stream[T]] =
    new SinkPut(owner, owner.collector, owner.driveFromImpl(src, priority, _))

  def translateFrom[U <: Data](src: Stream[U])(assign: (T, U) => Unit): Stream[T] =
    owner.driveFromImpl(src, priority, dst => assign(dst, src.payload))

  def <<(in: Stream[T]): Stream[T] =
    owner.driveFromImpl(in, priority, _ := in.payload)
}

/** Multi-source backpressured sink with priority-grouped arbitration.
  *
  * Merges 0 inputs to idle, 1 input directly (zero arbitration, keeping `ready`
  * independent of `valid`), and 2+ inputs via strict priority across distinct
  * priority levels (`lowerFirst`, higher `Int` wins) and fair `roundRobin`
  * among equal-priority callers. Single-input groups bypass arbitration cleanly.
  */
class StreamSink[T <: Data](val dataType: HardType[T]) extends Area with StreamSinkPort[T] {
  val stream: Stream[T] = Stream(dataType)

  private[lib] val collector = new SinkCollector[(Stream[T], Int)](this)(buildMerge)

  protected override def owner: StreamSink[T] = this
  protected override def priority: Int = 0

  /** Returns a producer-side view targeting this sink at the given priority (higher `p` wins). */
  def withPriority(p: Int): StreamSinkPort[T] = new StreamSinkPort[T] {
    protected override val owner: StreamSink[T] = StreamSink.this
    protected override val priority: Int = p
  }

  private[lib] def putImpl(cond: Bool, prio: Int, assign: T => Unit): Stream[T] = {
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
    collector.register((req, prio))
    req
  }

  private[lib] def driveFromImpl(src: Stream[_], prio: Int, assign: T => Unit): Stream[T] = {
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
    collector.register((req, prio))
    req
  }

  /** Marks the consumer as always-ready (e.g. an SRAM write port arbitrated across multiple callers). */
  def freeRun(): this.type = {
    stream.freeRun()
    this
  }

  /** Registers handshake side effects without implicitly driving `stream.ready`. */
  def onFire(body: T => Unit): Unit = when(stream.fire) { body(stream.payload) }

  private def arbitrate(
      inputs: Seq[Stream[T]],
      factory: StreamArbiterFactory,
      name: String
  ): Stream[T] = inputs match {
    case Seq(single) => single
    case _ =>
      val arb = factory.build(dataType, inputs.size)
      arb.setCompositeName(this, name, true)
      inputs.lazyZip(arb.io.inputs).foreach(_ >> _)
      arb.io.output
  }

  private def buildMerge(entries: Seq[(Stream[T], Int)]): Unit = entries match {
    case Seq() =>
      stream.setIdle()
    case Seq((single, _)) =>
      stream << single
    case _ =>
      val groups = entries.zipWithIndex
        .groupBy { case ((_, prio), _) => prio }
        .toSeq
        .sortBy { case (prio, _) => -prio }
        .map { case (prio, members) =>
          val ordered = members.sortBy(_._2).map(_._1._1)
          val tag = if (prio < 0) s"n${-prio}" else s"p$prio"
          arbitrate(ordered, StreamArbiterFactory().roundRobin, s"rr_$tag")
        }
      stream << arbitrate(groups, StreamArbiterFactory().lowerFirst, "arbiter")
  }
}

object StreamSink {
  def apply[T <: Data](dataType: HardType[T]): StreamSink[T] = new StreamSink(dataType)
}
