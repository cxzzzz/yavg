package yavg.misc

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.{StreamArbiterFactory, StreamFifo}
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import yavg.lib.HardMap
import yavg.lib.pipeline.{ArbiterLink, DemuxLink, FifoLink, MuxLink, ReorderLink}

import scala.collection.mutable

trait LinkBuilder {

  class LinkCollector {
    val links = mutable.ArrayBuffer[Link]()
    def add(link:Link): Unit = links += link
  }

  implicit val linkCollector = new LinkCollector

  implicit class NodeExt(node:Node) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDown(node)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUp(node)

    def <<(that:Node): Node = node <<DR()<< that
    def >>(that:Node): Node = node >>DR()>> that
    def <-<(that:Node): Node = node <<S()<< that
    def >->(that:Node): Node = node >>S()>> that
  }

  implicit class NodeSeqExt(nodeSeq: Seq[Node]) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDowns(nodeSeq)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUps(nodeSeq)
  }

  trait LinkGenerator[T <: Link] {
    var ups: Seq[Node] = null
    var downs: Seq[Node] = null

    def up: Node = {
      assert(ups.size == 1); ups.head
    }

    def down: Node = {
      assert(downs.size == 1); downs.head
    }

    def setUps(nodes: Seq[Node]): this.type = {
      assert(ups == null)
      ups = nodes
      this
    }

    def setUp(node: Node): this.type = setUps(Seq(node))

    def setDowns(nodes: Seq[Node]): this.type = {
      assert(downs == null)
      downs = nodes
      this
    }

    def setDown(node: Node): this.type = setDowns(Seq(node))

    def build: T

    def buildWithName: T = {
      val link = build
      if(link.ups.length == 1) {
        link.setPartialName(link.ups.head, s"down${link.getClass.getSimpleName}")
      }else if(link.downs.length == 1) {
        link.setPartialName(link.downs.head, s"up${link.getClass.getSimpleName}")
      }else {
        throw new Exception("LinkGenerator.buildWithName: not support")
      }
      link
    }

  }

  trait DULinkGenerator[T <: Link] extends LinkGenerator[T] {
    def <<(that: Node)(implicit linkCollector: LinkCollector): Node = {
      linkCollector.add(this.setUp(that).buildWithName)
      that
    }

    def <<(that: Seq[Node])(implicit linkCollector: LinkCollector): Seq[Node] = {
      linkCollector.add(this.setUps(that).buildWithName)
      that
    }
  }

  trait UDLinkGenerator[T <: Link] extends LinkGenerator[T] {
    def >>(that: Node)(implicit linkCollector: LinkCollector): Node = {
      linkCollector.add(this.setDown(that).buildWithName)
      that
    }

    def >>(that: Seq[Node])(implicit linkCollector: LinkCollector): Seq[Node] = {
      linkCollector.add(this.setDowns(that).buildWithName)
      that
    }
  }

  trait BIDirectionLinkGenerator[T <: Link] extends DULinkGenerator[T] with UDLinkGenerator[T]

  case class DR() extends BIDirectionLinkGenerator[DirectLink] {
    def build = DirectLink(up, down)
  }

  case class S() extends BIDirectionLinkGenerator[StageLink] {
    def build = StageLink(up, down)
  }

  case class FK(synchronous: Boolean = false) extends BIDirectionLinkGenerator[ForkLink] {
    def build = ForkLink(up, downs, synchronous = synchronous)
  }

  case class J() extends BIDirectionLinkGenerator[JoinLink] {
    def build = JoinLink(ups, down)
  }

  case class DM(select:UInt) extends BIDirectionLinkGenerator[DemuxLink] {
    def build = DemuxLink(up, downs)(select)
  }

  case class M(select:UInt) extends BIDirectionLinkGenerator[MuxLink] {
    def build = MuxLink(ups, down)(select)
  }

  case class A(arbiterFactory: Option[StreamArbiterFactory]=None) extends BIDirectionLinkGenerator[ArbiterLink] {
    def build = ArbiterLink(arbiterFactory)(ups, down)
  }

  case class FF(depth:Int,fifoGen:Option[(Int,HardMap)=>StreamFifo[HardMap]]=None) extends BIDirectionLinkGenerator[FifoLink] {
    def build = FifoLink(depth,fifoGen)(up, down)
  }

  case class R(depth:Int)(upSelect:UInt,downSelect:UInt) extends BIDirectionLinkGenerator[ReorderLink] {
    def build = ReorderLink(depth)(up, down)(upSelect, downSelect)
  }

  case class C() extends BIDirectionLinkGenerator[CtrlLink]{
    override def build = CtrlLink(up, down)
  }

}

trait PipelineService extends LinkBuilder {

  def getLinks() : Seq[Link] = linkCollector.links.toSeq

  def startNodes : Seq[Node]
  def endNodes : Seq[Node]
  def headNode = {
    assert(startNodes.size == 1)
    startNodes.head
  }
  def tailNode = {
    assert(endNodes.size == 1)
    endNodes.head
  }

  def outNodes: Seq[Node] = ???
  def inNodes: Seq[Node] = ???

}

trait PipelineBuilderPlugin extends FiberPlugin with LinkBuilder {
  val buildLink = during build {
    Fiber.awaitCheck()

    val pipelines = host.list[PipelineService]
    val links = pipelines.flatMap(_.getLinks()) ++ linkCollector.links
    Builder(links)
  }
}