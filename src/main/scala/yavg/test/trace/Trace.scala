package yavg.test.trace

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

/**
 * Base trait for collecting trace events.
 * Supports subscription mechanism for real-time event notification.
 */
trait Trace[E <: TraceEvent] {
  val events = new ArrayBuffer[E]()
  private val listeners = mutable.ListBuffer[E => Unit]()

  /** Add an event to the trace and notify all subscribers. */
  def add(event: E): Unit = {
    events += event
    listeners.foreach(_(event))
  }

  /** Subscribe to event notifications. */
  def subscribe(listener: E => Unit): Unit = listeners += listener

  /** Remove all subscribed listeners (used when reusing a compiled DUT across simulations). */
  def clearListeners(): Unit = listeners.clear()

  /** Reset the trace, clearing all events. Subscribers are preserved. */
  def reset(): Unit = {
    events.clear()
    // listeners are preserved to maintain subscription
  }
}

/**
 * Trait for hardware traces that support recording during simulation.
 */
trait HardTrace[E <: TraceEvent] extends Trace[E] {
  /** Start recording trace events (typically spawns simulation threads). */
  def record(): Unit
}
