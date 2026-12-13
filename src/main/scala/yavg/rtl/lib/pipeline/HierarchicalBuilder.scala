package yavg.rtl.lib.pipeline

import spinal.core.Component
import spinal.lib.misc.pipeline._

import scala.collection.mutable

/** Pipeline builder equivalent to `spinal.lib.misc.pipeline.Builder`, except
  * each Link and Node elaborates inside its own creating Component (and
  * `StageLink` elaborates inside `down.component` where its registers live).
  */
object HierarchicalBuilder {

  private def reworkIfNonNull[T](c: Component)(body: => T): T =
    if (c != null) c.rework(body) else body

  private def linkTarget(l: Link): Component = l match {
    case s: StageLink => s.down.component
    case other        => other.component
  }

  def apply(links: scala.collection.Seq[Link]): Unit = {
    links.foreach { l =>
      reworkIfNonNull(linkTarget(l)) { l.nodeSetup() }
    }
    traverseLinks(links, _.downs, _.ups, _.down, _.up) { l =>
      reworkIfNonNull(linkTarget(l)) { l.propagateUp() }
    }
    traverseLinks(links, _.ups, _.downs, _.up, _.down) { l =>
      reworkIfNonNull(linkTarget(l)) { l.propagateDown() }
    }

    // Materialize every propagated payload wire inside its owning Node's
    // component before any Link.build() runs, so StageLink registers are never
    // allocated in an adjacent component by a cross-component DirectLink.
    val nodes = links.flatMap(l => l.ups ++ l.downs).distinct
    for (n <- nodes) {
      val missing =
        n.fromUp.payload.intersect(n.fromDown.payload).filterNot(n.keyToData.contains)
      if (missing.nonEmpty) {
        reworkIfNonNull(n.component) {
          for (k <- missing) n(k)
        }
      }
    }

    links.foreach { l =>
      reworkIfNonNull(linkTarget(l)) { l.build() }
    }
    nodes.foreach { n =>
      reworkIfNonNull(n.component) { n.build() }
    }
  }

  private def traverseLinks(
      connectors: scala.collection.Seq[Link],
      entryNodes: Link => scala.collection.Seq[Node],
      exitNodes: Link => scala.collection.Seq[Node],
      prevLink: Node => Link,
      nextLink: Node => Link
  )(step: Link => Unit): Unit = {
    val solved = mutable.LinkedHashSet[Node]()
    val seeds = mutable.ArrayBuffer[Link]()
    seeds ++= connectors.filter(c => entryNodes(c).forall(prevLink(_) == null))
    while (seeds.nonEmpty) {
      val batch = seeds.toArray
      seeds.clear()
      for (e <- batch) {
        step(e)
        for (n <- exitNodes(e)) {
          solved += n
          val nxt = nextLink(n)
          if (
            nxt != null && entryNodes(nxt).forall(en =>
              solved.contains(en) || prevLink(en) == null
            )
          ) {
            seeds += nxt
          }
        }
      }
    }
  }
}
