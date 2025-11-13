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
    val links = mutable.ArrayBuffer[Link]()
    def add(link:Link): Unit = links += link
  }

  implicit val linkCollector = new LinkCollector

  implicit class NodePimper(node:Node) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDown(node)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUp(node)

    def <<(that:Node): Node = node <<DR()<< that
    def >>(that:Node): Node = node >>DR()>> that
    def <-<(that:Node): Node = node <<S()<< that
    def >->(that:Node): Node = node >>S()>> that

    def <<(that:CtrlNode): Node = node <<DR()<< that
    def >>(that:CtrlNode): Node = node >>DR()>> that
    def <-<(that:CtrlNode): Node = node <<S()<< that
    def >->(that:CtrlNode): Node = node >>S()>> that

  }

  implicit class CtrlNodePimper(ctrlNode:CtrlNode) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDown(ctrlNode.up)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUp(ctrlNode.down)

    def <<(that:Node): Node = ctrlNode <<DR()<< that
    def >>(that:Node): Node = ctrlNode >>DR()>> that
    def <-<(that:Node): Node = ctrlNode <<S()<< that
    def >->(that:Node): Node = ctrlNode >>S()>> that

    def <<(that:CtrlNode): Node = ctrlNode <<DR()<< that
    def >>(that:CtrlNode): Node = ctrlNode >>DR()>> that
    def <-<(that:CtrlNode): Node = ctrlNode <<S()<< that
    def >->(that:CtrlNode): Node = ctrlNode >>S()>> that
  }

  implicit class NodeSeqPimper(nodeSeq: Seq[Node]) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDowns(nodeSeq)
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUps(nodeSeq)
  }

  implicit class CtrlNodeSeqPimper(ctrlNodeSeq: Seq[CtrlNode]) {
    def <<[LT <: Link](linkGen: DULinkGenerator[LT]): DULinkGenerator[LT] = linkGen.setDowns(ctrlNodeSeq.map(_.up))
    def >>[LT <: Link](linkGen: UDLinkGenerator[LT]): UDLinkGenerator[LT] = linkGen.setUps(ctrlNodeSeq.map(_.down))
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
  sealed trait DummyImplicit
  implicit object DummyImplicit extends DummyImplicit

  trait DULinkGenerator[T <: Link] extends LinkGenerator[T] {
    def <<(that: Node)(implicit linkCollector: LinkCollector): Node = {
      linkCollector.add(this.setUp(that).buildWithName)
      that
    }

    def <<(that: Seq[Node])(implicit linkCollector: LinkCollector): Seq[Node] = {
      linkCollector.add(this.setUps(that).buildWithName)
      that
    }

    def <<(that: CtrlNode)(implicit linkCollector: LinkCollector): Node = {
      linkCollector.add(this.setUp(that.down).buildWithName)
      linkCollector.add(that)
      that.up
    }

    def <<(that: Seq[CtrlNode])(implicit linkCollector: LinkCollector, dummy: DummyImplicit): Seq[Node] = {
      linkCollector.add(this.setUps(that.map(_.down)).buildWithName)
      that.foreach(linkCollector.add)
      that.map(_.up)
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

    def >>(that: CtrlNode)(implicit linkCollector: LinkCollector): Node = {
      linkCollector.add(this.setDown(that.up).buildWithName)
      linkCollector.add(that)
      that.down
    }

    def >>(that: Seq[CtrlNode])(implicit linkCollector: LinkCollector, dummy: DummyImplicit): Seq[Node] = {
      linkCollector.add(this.setDowns(that.map(_.up)).buildWithName)
      that.foreach(linkCollector.add)
      that.map(_.down)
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

  def headNodes : Seq[Node]
  def tailNodes : Seq[Node]
  def headNode = {
    assert(headNodes.size == 1)
    headNodes.head
  }
  def tailNode = {
    assert(tailNodes.size == 1)
    tailNodes.head
  }

  def outNodes: Seq[Node] = ???
  def inNodes: Seq[Node] = ???

}


