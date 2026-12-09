package yavg.rtl.core.issue.regfile

import spinal.core._
import spinal.lib.Flow
import spinal.lib.misc.pipeline._
import yavg.rtl.lib.FiberPlugin
import yavg.isa.RegSrcOperand
import yavg.rtl.lib.pipeline.{PayloadArea, TypedNode}
import yavg.rtl.misc.PipelineService

import scala.collection.mutable

case class WriteBackPayload(addrWidth: Int, dataWidth: Int, dataParal: Int)
    extends PayloadArea {
  val value = Payload(Vec.fill(dataParal) { Bits(dataWidth bits) })
  val addr = Payload(UInt(addrWidth bits))
  val strb = Payload(Bits(dataWidth / 8 bits))
  val mask = Payload(Bits(dataParal bits))
}

class WarpRegfilePlugin(
    val registerNum: Int,
    val dataWidth: Int,
    val dataParal: Int,
    val wbPayload: WriteBackPayload
) extends FiberPlugin
    with WarpRegfileService
    with PipelineService {

  assert(wbPayload.addrWidth == log2Up(registerNum))
  assert(wbPayload.dataWidth == dataWidth)
  assert(wbPayload.dataParal == dataParal)

  val srcs = mutable.LinkedHashSet[RegSrcOperand]()

  override def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == log2Up(registerNum))
    srcs.add(src)
  }

  val wbPriorities = mutable.LinkedHashMap[Node, Int]()

  override def addWriteBackNode(priority: Int) = {
    val wbInNode = new TypedNode(wbPayload)
      .setCompositeName(this.logic, postfix = s"${wbPriorities.size}")
    wbPriorities(wbInNode) = priority
    wbInNode
  }

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)
  override def wbCommit: Flow[WriteBackCommit] = pre.wbCommit

  override def getWarpRegfileValue: Vec[Vec[Bits]] = logic.regfileValue

  val pre = during setup new Area {
    val wbCommit = Flow(WriteBackCommit(log2Up(registerNum), dataParal))
  }

  val logic = during build new Area {
    val regfileValue = Vec.fill(dataParal) {
      Vec.fill(registerNum)(Bits(dataWidth bits))
    }

    // val register = Mem.fill(registerNum){Vec.fill(dataParal){Bits(dataWidth bits)}}
    // register.init(Seq.fill(registerNum){Vec.fill(dataParal){B(0)}})
    val register = Vec.fill(registerNum) {
      Vec.fill(dataParal) { Reg(Bits(dataWidth bits)) init 0 }
    }

    val wbCtrl = CtrlLink()
    val wbNode = Node()
    wbPriorities.toSeq.sortBy(_._2).map(_._1) >> ArbiterL() >> wbCtrl >> wbNode
    wbCtrl.throwWhen(wbCtrl(wbPayload.addr) === 0, usingReady = true)

    wbNode.driveTo(pre.wbCommit) { (commit, node) =>
      commit.addr := node(wbPayload.addr)
      commit.threadMask := node(wbPayload.mask)
    }

    val wbLogic = new wbNode.Area {
      when(isFiring) {
        for (i <- 0 until dataParal) {
          for (j <- 0.until(dataWidth, step = 8)) {
            when(wbPayload.mask(i) && wbPayload.strb(j / 8)) {
              register(wbPayload.addr)(i)(j until j + 8) := wbPayload.value(i)(
                j until j + 8
              )
            }
          }
        }
      }
    }

    val inNode, readRegNode, outNode = new Node
    inNode >> readRegNode >-> outNode
    val readLogic = new readRegNode.Area {
      for (src <- srcs) {
        for (i <- 0 until dataParal) {
          this(src.value, i).assignDontCare()
          when(src.valid) {
            this(src.value, i) := register(src.addr).apply(i)
          }
        }
      }
    }

    for (i <- 0 until dataParal) {
      for (j <- 0 until registerNum) {
        regfileValue(i)(j) := register(U(j, width = log2Up(registerNum) bits))(
          i
        )
      }
    }
  }
}
