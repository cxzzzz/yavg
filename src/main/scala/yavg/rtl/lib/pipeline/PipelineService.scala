package yavg.rtl.lib.pipeline

import spinal.core._
import spinal.lib.{StreamArbiterFactory, StreamFifo}
import spinal.lib.misc.pipeline._

import scala.collection.mutable
import scala.language.implicitConversions

/** Uniform pipeline connection endpoint wrapping either a raw Node or a
  * CtrlLink.
  */
sealed trait PipelineEndpoint {
  def asUp(subLinks: mutable.ArrayBuffer[Link]): Node
  def asDown(subLinks: mutable.ArrayBuffer[Link]): Node
}

object PipelineEndpoint {
  implicit def fromNode(n: Node): PipelineEndpoint = new PipelineEndpoint {
    override def asUp(subLinks: mutable.ArrayBuffer[Link]): Node = n
    override def asDown(subLinks: mutable.ArrayBuffer[Link]): Node = n
  }

  implicit def fromCtrl(c: spinal.lib.misc.pipeline.CtrlLink): PipelineEndpoint = new PipelineEndpoint {
    override def asUp(subLinks: mutable.ArrayBuffer[Link]): Node = {
      subLinks += c
      c.down
    }
    override def asDown(subLinks: mutable.ArrayBuffer[Link]): Node = {
      subLinks += c
      c.up
    }
  }

  implicit def seqToEndpoints[T](xs: Seq[T])(implicit
      ev: T => PipelineEndpoint
  ): Seq[PipelineEndpoint] =
    xs.map(ev)
}

trait LinkBuilder {

  protected val collectedLinks: mutable.LinkedHashSet[Link] =
    mutable.LinkedHashSet[Link]()

  implicit class EndpointPimper[T](val ep: T)(implicit
      ev: T => PipelineEndpoint
  ) {
    def >>[LT <: Link](linkGen: SingleUpLinkGen[LT]): linkGen.type =
      linkGen.setUp(ev(ep))
    def <<[LT <: Link](linkGen: SingleDownLinkGen[LT]): linkGen.type =
      linkGen.setDown(ev(ep))

    def <<(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) << DirectL() << that
    def >>(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) >> DirectL() >> that
    def <-<(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) << StageL() << that
    def >->(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) >> StageL() >> that
    def </<(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) << S2ML() << that
    def >/>(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) >> S2ML() >> that
    def <-/<(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) <-< Node() </< that
    def >/->(that: PipelineEndpoint): PipelineEndpoint =
      ev(ep) >/> Node() >-> that
  }

  implicit class EndpointSeqPimper[T](val eps: Seq[T])(implicit
      ev: T => PipelineEndpoint
  ) {
    def >>[LT <: Link](linkGen: MultiUpLinkGen[LT]): linkGen.type =
      linkGen.setUps(eps.map(ev))
    def <<[LT <: Link](linkGen: MultiDownLinkGen[LT]): linkGen.type =
      linkGen.setDowns(eps.map(ev))
  }

  trait LinkGenerator[T <: Link] {
    var ups: Seq[Node] = null
    var downs: Seq[Node] = null
    val subLinks = mutable.ArrayBuffer[Link]()

    def up: Node = {
      assert(ups.size == 1)
      ups.head
    }

    def down: Node = {
      assert(downs.size == 1)
      downs.head
    }

    def setUps(nodes: Seq[PipelineEndpoint]): this.type = {
      assert(ups == null)
      ups = nodes.map(_.asUp(subLinks))
      this
    }

    def setUp(node: PipelineEndpoint): this.type = setUps(Seq(node))

    def setDowns(nodes: Seq[PipelineEndpoint]): this.type = {
      assert(downs == null)
      downs = nodes.map(_.asDown(subLinks))
      this
    }

    def setDown(node: PipelineEndpoint): this.type = setDowns(Seq(node))

    def build: T

    def buildWithName: T = {
      val link = build
      if (link.ups.length == 1) {
        link.setPartialName(
          link.ups.head,
          s"down${link.getClass.getSimpleName}"
        )
      } else if (link.downs.length == 1) {
        link.setPartialName(
          link.downs.head,
          s"up${link.getClass.getSimpleName}"
        )
      } else {
        throw new Exception("LinkGenerator.buildWithName: not support")
      }
      link
    }
    protected def finish(): Unit = {
      collectedLinks += buildWithName
      collectedLinks ++= subLinks
    }
  }

  trait SingleUpLinkGen[T <: Link] extends LinkGenerator[T] {
    def <<(that: PipelineEndpoint): PipelineEndpoint = {
      this.setUp(that).finish()
      that
    }
  }

  trait MultiUpLinkGen[T <: Link] extends LinkGenerator[T] {
    def <<(that: Seq[PipelineEndpoint]): Seq[PipelineEndpoint] = {
      this.setUps(that).finish()
      that
    }
  }

  trait SingleDownLinkGen[T <: Link] extends LinkGenerator[T] {
    def >>(that: PipelineEndpoint): PipelineEndpoint = {
      this.setDown(that).finish()
      that
    }
  }

  trait MultiDownLinkGen[T <: Link] extends LinkGenerator[T] {
    def >>(that: Seq[PipelineEndpoint]): Seq[PipelineEndpoint] = {
      this.setDowns(that).finish()
      that
    }
  }

  trait OneToOneLinkGen[T <: Link]
      extends SingleUpLinkGen[T]
      with SingleDownLinkGen[T]
  trait OneToManyLinkGen[T <: Link]
      extends SingleUpLinkGen[T]
      with MultiDownLinkGen[T]
  trait ManyToOneLinkGen[T <: Link]
      extends MultiUpLinkGen[T]
      with SingleDownLinkGen[T]

  case class DirectL() extends OneToOneLinkGen[DirectLink] {
    def build = DirectLink(up, down)
  }

  case class StageL() extends OneToOneLinkGen[StageLink] {
    def build = StageLink(up, down)
  }

  case class S2ML() extends OneToOneLinkGen[S2MLink] {
    def build = S2MLink(up, down)
  }

  case class ForkL(synchronous: Boolean = false)
      extends OneToManyLinkGen[ForkLink] {
    def build = ForkLink(up, downs, synchronous = synchronous)
  }

  case class JoinL() extends ManyToOneLinkGen[JoinLink] {
    def build = JoinLink(ups, down)
  }

  case class DemuxL(select: UInt) extends OneToManyLinkGen[DemuxLink] {
    def build = DemuxLink(up, downs)(select)
  }

  case class MuxL(select: UInt) extends ManyToOneLinkGen[MuxLink] {
    def build = MuxLink(ups, down)(select)
  }

  case class ArbiterL(arbiterFactory: Option[StreamArbiterFactory] = None)
      extends ManyToOneLinkGen[ArbiterLink] {
    def build = ArbiterLink(arbiterFactory)(ups, down)
  }

  case class FifoL(
      depth: Int,
      fifoGen: Option[(Int, HardType[Bits]) => StreamFifo[Bits]] = None
  ) extends OneToOneLinkGen[FifoLink] {
    def build = FifoLink(depth, fifoGen)(up, down)
  }

  case class DecoupleL() extends OneToOneLinkGen[FifoLink] {
    def build = FifoLink(
      depth = 2,
      fifoGen = Some((d, t) =>
        new StreamFifo(t, d, withAsyncRead = true, forFMax = true, useVec = true)
      )
    )(up, down)
  }

  case class ReorderL(depth: Int)(upSelect: UInt, downSelect: UInt)
      extends OneToOneLinkGen[ReorderLink] {
    def build = ReorderLink(depth)(up, down)(upSelect, downSelect)
  }

  case class CtrlL() extends OneToOneLinkGen[CtrlLink] {
    override def build = CtrlLink(up, down)
  }
}

class PipelineArea extends Area with LinkBuilder {
  def build(): Unit = Builder(collectedLinks.toSeq)
}

trait PipelineService extends LinkBuilder {

  def getLinks(): Seq[Link] = collectedLinks.toSeq

  def headNodes: Seq[Node]
  def tailNodes: Seq[Node]
  def headNode: Node = {
    assert(headNodes.size == 1)
    headNodes.head
  }
  def tailNode: Node = {
    assert(tailNodes.size == 1)
    tailNodes.head
  }
}
