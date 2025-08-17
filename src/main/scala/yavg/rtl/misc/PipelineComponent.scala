package yavg.rtl.misc

import spinal.core._
import spinal.core.fiber.Fiber
import spinal.core.internals.AssignmentStatement
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.{FiberPlugin, PluginHost}
import yavg.rtl.lib.DefaultLinkedHashMap

import scala.collection.mutable

abstract class PipelineComponent extends Component {

  val host = new PluginHost

  def getStartNodes: Seq[Node] = {
    val links = host.list[PipelineService].flatMap(_.getLinks())
    val upNodes = links.flatMap(_.ups).toSet
    val downNodes = links.flatMap(_.downs).toSet
    (upNodes -- downNodes).toSeq
  }

  def getEndNodes: Seq[Node] = {
    val links = host.list[PipelineService].flatMap(_.getLinks())
    val upNodes = links.flatMap(_.ups).toSet
    val downNodes = links.flatMap(_.downs).toSet
    (downNodes -- upNodes).toSeq
  }

  def inputNodes: Seq[Node]
  def outputNodes: Seq[Node]

  def ios: Seq[()=>Data]

  def plugins: Seq[FiberPlugin]

  def build():Unit = {
    host.asHostOf(plugins :+ new BuilderPlugin())
  }

  class BuilderPlugin extends FiberPlugin {

    class FakeBuilder {

      val nodeFromUpPayloads = new DefaultLinkedHashMap[Node, mutable.Set[NamedTypeKey]](default = mutable.Set[NamedTypeKey]())
      val nodeFromDownPayloads = new DefaultLinkedHashMap[Node, mutable.Set[NamedTypeKey]](default = mutable.Set[NamedTypeKey]())

      def propagateDownAll(link:Link): Unit = {
        for(up <- link.ups; down <- link.downs) {
          nodeFromUpPayloads(down).addAll(nodeFromUpPayloads(up))
          nodeFromUpPayloads(down).addAll(up.keyToData.keys)
        }
      }
      def propagateUpAll(link:Link): Unit = {
        for (up <- link.ups; down <- link.downs) {
          nodeFromDownPayloads(up).addAll(nodeFromDownPayloads(down))
          nodeFromDownPayloads(up).addAll(down.keyToData.keys)
        }
      }


      def propagateDown(connectors:Seq[Link]): Unit = {
        val solved = mutable.ArrayBuffer[Node]()
        val seeds = mutable.ArrayBuffer[Link]()
        seeds ++= connectors.filter(c => c.ups.isEmpty || c.ups.forall(_.up == null))
        while (seeds.nonEmpty) {
          val tmp = seeds.toArray
          seeds.clear()
          for (e <- tmp) {
            //          println(s"PR DOWN $e")
            propagateDownAll(e)
            for (d <- e.downs) {
              solved += d
              if (d.down != null && d.down.ups.forall(u => solved.contains(u) || u.up == null)) {
                seeds += d.down
              }
            }
          }
        }
      }

      def propagateUp(connectors:Seq[Link]): Unit = {
        val solved = mutable.ArrayBuffer[Node]()
        val seeds = mutable.ArrayBuffer[Link]()
        seeds ++= connectors.filter(c => c.downs.isEmpty || c.downs.forall(_.down == null))
        while (seeds.nonEmpty) {
          val tmp = seeds.toArray
          seeds.clear()
          for (e <- tmp) {
            //          println(s"PR UP $e")
            propagateUpAll(e)
            for (d <- e.ups) {
              solved += d
              if (d.up != null && d.up.downs.forall(u => solved.contains(u) || u.down == null)) {
                seeds += d.up
              }
            }
          }
        }
      }

      def propogate(connectors:Seq[Link]): Unit = {
        //for (c <- connectors) c.nodeSetup()
        propagateUp(connectors)
        propagateDown(connectors)
        //for (c <- connectors) c.build()
      }
    }

    val logic = during build new Area{
      Fiber.awaitCheck()

      val chunks = host.list[PipelineService].toSeq
      val links = chunks.flatMap(_.getLinks())
      val fakeBuilder = new FakeBuilder
      fakeBuilder.propogate(links)

      val nodes = links.flatMap(link => link.ups ++ link.downs).toSet
      val nodePayloadsAssignments = mutable.LinkedHashMap[BaseType, mutable.Set[AssignmentStatement]]()
      val assignedPayloads = mutable.LinkedHashSet[NamedTypeKey]()

      def getAllNodePayloadAssignments(node:Node, key:NamedTypeKey) = {
        var assigned = false
        def helper(data:Data): Unit = {
          data match{
            case b: BaseType => b.foreachStatements{
              case s: AssignmentStatement => {
                nodePayloadsAssignments.getOrElseUpdate(b, mutable.Set[AssignmentStatement]()).add(s)
                assigned = true
              }
              case _ =>
              }
            case m: MultiData => m.elements.map(_._2).foreach(helper)
            }
          }
        helper(node.keyToData(key))
        if(assigned) assignedPayloads.add(key)
      }
      nodes.map(node => node.keyToData.foreach(kv => getAllNodePayloadAssignments(node, kv._1)))

      outputNodes.foreach(n => (fakeBuilder.nodeFromUpPayloads(n) ++ n.keyToData.keys).foreach(n(_).asOutput()))
      outputNodes.foreach(n => {n.valid.asOutput() ; n.ready.asInput()})
      inputNodes.foreach(n => (fakeBuilder.nodeFromDownPayloads(n) ++ n.keyToData.keys).filter(!assignedPayloads.contains(_)).foreach(n(_).asInput()))
      inputNodes.foreach(n => {n.valid.asInput(); n.ready.asOutput()})


      ios.foreach(_())
      Builder(links)

      //inputNodes.foreach(n=>println(s"input payloads: ${n}, ${fakeBuilder.nodeFromDownPayloads(n)}, ${n.keyToData.keys}"))
      println(s"start nodes:${getStartNodes}")
      println(s"end nodes:${getEndNodes}")

      println(s"output nodes:${outputNodes}")
      println(s"input nodes:${inputNodes}")

      def removeRedundantNodePayloadAssignments(node:Node, key:NamedTypeKey): Unit = {
        def helper(data:Data): Unit = {
          data match{
            case b: BaseType if nodePayloadsAssignments.contains(b) => b.foreachStatements{
              case s: AssignmentStatement => if(!nodePayloadsAssignments(b).contains(s)) s.removeStatement()
              case _ =>
            }
            case m: MultiData => m.elements.map(_._2).foreach(helper)
            case _ =>
          }
        }
        helper(node.keyToData(key))
      }
      nodes.map(node => node.keyToData.foreach(kv => removeRedundantNodePayloadAssignments(node, kv._1)))
    }
  }
}
