package yavg.rtl.misc

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.lib.{StreamArbiterFactory, StreamFifo}
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import yavg.rtl.lib.HardMap
import yavg.rtl.lib.pipeline.{ArbiterLink, CtrlNode, DemuxLink, FifoLink, MuxLink, ReorderLink}

import scala.collection.mutable

trait LinkBuilder {

  class LinkCollector {
    val links = mutable.Set[Link]()
    def add(link:Link): Unit = links += link
  }

  implicit val linkCollector = new LinkCollector

  implicit class NodePimper(node:NodeBaseApi) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDown(node)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUp(node)

    def <<(that:NodeBaseApi): NodeBaseApi = node <<DirectL()<< that
    def >>(that:NodeBaseApi): NodeBaseApi = node >>DirectL()>> that
    def <-<(that:NodeBaseApi): NodeBaseApi = node <<StageL()<< that
    def >->(that:NodeBaseApi): NodeBaseApi = node >>StageL()>> that
  }

  implicit class NodeSeqPimper(nodeSeq: Seq[NodeBaseApi]) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDowns(nodeSeq)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUps(nodeSeq)
  }

  trait LinkGenerator[T <: Link] {
    var ups: Seq[Node] = null
    var downs: Seq[Node] = null
    val subLinks = mutable.ArrayBuffer[Link]()

    def up: Node = {
      assert(ups.size == 1); ups.head
    }

    def down: Node = {
      assert(downs.size == 1); downs.head
    }

    def setUps(nodes: Seq[NodeBaseApi]): this.type = {
      assert(ups == null)
      ups = nodes.map{
        case n:Node => n
        case n:CtrlNode => subLinks.addOne(n) ; n.down
      }
      this
    }

    def setUp(node: NodeBaseApi): this.type = setUps(Seq(node))

    def setDowns(nodes: Seq[NodeBaseApi]): this.type = {
      assert(downs == null)
      downs = nodes.map{
        case n:Node => n
        case n:CtrlNode =>  subLinks.addOne(n) ; n.up
      }
      this
    }

    def setDown(node: NodeBaseApi): this.type = setDowns(Seq(node))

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
  sealed trait DummyImplicit
  implicit object DummyImplicit extends DummyImplicit

  trait DULinkGenerator[T <: Link] extends LinkGenerator[T] {
    def <<(that: NodeBaseApi)(implicit linkCollector: LinkCollector): NodeBaseApi = {
      (this.setUp(that).buildWithName +:this.subLinks).foreach(linkCollector.add)
      that
    }

    def <<(that: Seq[NodeBaseApi])(implicit linkCollector: LinkCollector): Seq[NodeBaseApi] = {
      (this.setUps(that).buildWithName +: this.subLinks).foreach(linkCollector.add)
      that
    }
  }

  trait UDLinkGenerator[T <: Link] extends LinkGenerator[T] {
    def >>(that: NodeBaseApi)(implicit linkCollector: LinkCollector): NodeBaseApi = {
      (this.setDown(that).buildWithName +: this.subLinks).foreach(linkCollector.add)
      that
    }

    def >>(that: Seq[NodeBaseApi])(implicit linkCollector: LinkCollector): Seq[NodeBaseApi] = {
      (this.setDowns(that).buildWithName +: this.subLinks).foreach(linkCollector.add)
      that
    }
  }

  trait BIDirectionLinkGenerator[T <: Link] extends DULinkGenerator[T] with UDLinkGenerator[T]

  case class DirectL() extends BIDirectionLinkGenerator[DirectLink] {
    def build = DirectLink(up, down)
  }

  case class StageL() extends BIDirectionLinkGenerator[StageLink] {
    def build = StageLink(up, down)
  }

  case class ForkL(synchronous: Boolean = false) extends BIDirectionLinkGenerator[ForkLink] {
    def build = ForkLink(up, downs, synchronous = synchronous)
  }

  case class JoinL() extends BIDirectionLinkGenerator[JoinLink] { def build = JoinLink(ups, down)
  }

  case class DemuxL(select:UInt) extends BIDirectionLinkGenerator[DemuxLink] {
    def build = DemuxLink(up, downs)(select)
  }

  case class MuxL(select:UInt) extends BIDirectionLinkGenerator[MuxLink] {
    def build = MuxLink(ups, down)(select)
  }

  case class ArbiterL(arbiterFactory: Option[StreamArbiterFactory]=None) extends BIDirectionLinkGenerator[ArbiterLink] {
    def build = ArbiterLink(arbiterFactory)(ups, down)
  }

  case class FifoL(depth:Int, fifoGen:Option[(Int,HardMap)=>StreamFifo[HardMap]]=None) extends BIDirectionLinkGenerator[FifoLink] {
    def build = FifoLink(depth,fifoGen)(up, down)
  }

  case class ReorderL(depth:Int)(upSelect:UInt, downSelect:UInt) extends BIDirectionLinkGenerator[ReorderLink] {
    def build = ReorderLink(depth)(up, down)(upSelect, downSelect)
  }

  case class CtrlL() extends BIDirectionLinkGenerator[CtrlLink]{
    override def build = CtrlLink(up, down)
  }

}

trait PipelineService extends LinkBuilder {

  def getLinks() : Seq[Link] = linkCollector.links.toSeq

  def headNodes : Seq[NodeBaseApi]
  def tailNodes : Seq[NodeBaseApi]
  def headNode = {
    assert(headNodes.size == 1)
    headNodes.head
  }
  def tailNode = {
    assert(tailNodes.size == 1)
    tailNodes.head
  }

  def outNodes: Seq[NodeBaseApi] = ???
  def inNodes: Seq[NodeBaseApi] = ???

}


