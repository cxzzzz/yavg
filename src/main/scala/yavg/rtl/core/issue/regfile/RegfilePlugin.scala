package yavg.rtl.core.issue.regfile

import spinal.core._
import spinal.core.sim._
import spinal.lib.{Flow, StreamArbiterFactory}
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.{RegDstOperand, RegSrcOperand}
import yavg.rtl.lib.pipeline.{
  NoPayloadArea,
  PayloadArea,
  PipelineService,
  TypedNode
}
import yavg.rtl.lib.plugin.FiberPlugin

import scala.collection.mutable

case class WriteBackPayload(addrWidth: Int, dataWidth: Int, dataParal: Int)
    extends PayloadArea {
  val value = Payload(Vec.fill(dataParal) { Bits(dataWidth bits) })
  val addr = Payload(UInt(addrWidth bits))
  val strb = Payload(Bits(dataWidth / 8 bits))
  val mask = Payload(Bits(dataParal bits))
}

case class WriteBackCommit(addrWidth: Int, threadNum: Int) extends Bundle {
  val addr = UInt(addrWidth bits)
  val threadMask = Bits(threadNum bits)
}

trait RegfileService {
  def addSrcOperand(src: RegSrcOperand): Unit
  def addDstOperand(dst: RegDstOperand): Unit
  def setRegfileSimPublic(): Unit
  def readRegfileSim(warpId: Int, threadId: Int, addr: Int): BigInt

  def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload]
  def addWriteBackNode(
      rd: RegDstOperand,
      priority: Int
  ): TypedNode[NoPayloadArea]
}

class RegfilePlugin(cp: YavgCoreParam)
    extends FiberPlugin
    with PipelineService {
  private val regAddrWidth = log2Up(cp.gpRegisterNum)
  private val totalDepth = cp.warpNum * cp.gpRegisterNum

  val wbPayload = WriteBackPayload(
    addrWidth = regAddrWidth,
    dataWidth = cp.xlen,
    dataParal = cp.threadNumPerWarp
  )

  val srcs = mutable.LinkedHashSet[RegSrcOperand]()
  val wbPriorities = mutable.LinkedHashMap[Node, Int]()

  def addSrcOperand(src: RegSrcOperand): Unit = {
    assert(src.addrWidth == regAddrWidth)
    srcs.add(src)
  }

  def addWriteBackNode(priority: Int): TypedNode[WriteBackPayload] = {
    val wbInNode = new TypedNode(wbPayload)
      .setCompositeName(this.logic, postfix = s"wb_${wbPriorities.size}")
    wbPriorities(wbInNode) = priority
    wbInNode
  }

  def addWriteBackNode(
      rd: RegDstOperand,
      priority: Int
  ): TypedNode[NoPayloadArea] = {
    val postWbNode = addWriteBackNode(priority)
    val wbNode = new TypedNode(NoPayloadArea())
    wbNode >> CtrlL() >> postWbNode
    wbNode.down
      .asInstanceOf[CtrlLink]
      .throwWhen(!wbNode(rd.valid) || wbNode(rd.addr) === 0, usingReady = true)
    wbNode(postWbNode.addr) := wbNode(rd.addr)
    wbNode(postWbNode.value) := Vec(
      (0 until cp.threadNumPerWarp).map(wbNode(rd.value, _))
    )
    wbNode(postWbNode.mask) := wbNode(cp.threadMask)
    wbNode(postWbNode.strb) := wbNode(rd.strb)
    wbNode
  }

  def wbCommit(warpId: Int): Flow[WriteBackCommit] = pre.wbCommits(warpId)

  def setRegfileSimPublic(): Unit = {
    logic.banks.head.foreach(_.simPublic())
  }

  def readRegfileSim(warpId: Int, threadId: Int, addr: Int): BigInt = {
    if (addr == 0) BigInt(0)
    else logic.banks.head(threadId).getBigInt(warpId * cp.gpRegisterNum + addr)
  }

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  val pre = during setup new Area {
    val wbCommits = Vec.fill(cp.warpNum) {
      Flow(WriteBackCommit(regAddrWidth, cp.threadNumPerWarp))
    }
  }

  val logic = during build new Area {
    val copyCount = srcs.size max 1
    val banks = Seq.tabulate(copyCount, cp.threadNumPerWarp) { (_, _) =>
      val mem = Mem(Bits(cp.xlen bits), totalDepth)
      GenerationFlags.simulation {
        mem.initBigInt(Seq.fill(totalDepth)(BigInt(0)))
      }
      mem
    }

    val wbArbNode, wbNode = Node()
    wbPriorities.toSeq
      .sortBy(_._2)
      .map { case (wbIn, _) =>
        // Decouple both valid (RD_addr===0 throwWhen) and ready around the multi-port writeback arbiter.
        val wbIso = Node().setCompositeName(wbIn, "decouple")
        wbIn >> DecoupleL() >> wbIso
        wbIso
      } >> ArbiterL(Some(StreamArbiterFactory().roundRobin.noLock)) >> wbArbNode >-> wbNode

    val wbCommitAll = Flow(new Bundle {
      val warpId = UInt(log2Up(cp.warpNum) bits)
      val commit = WriteBackCommit(regAddrWidth, cp.threadNumPerWarp)
    })

    wbNode.driveTo(wbCommitAll) { (all, node) =>
      all.warpId := node(cp.warpId)
      all.commit.addr := node(wbPayload.addr)
      all.commit.threadMask := node(wbPayload.mask)
    }
    for (w <- 0 until cp.warpNum) {
      pre.wbCommits(w) << wbCommitAll
        .takeWhen(wbCommitAll.warpId === w)
        .translateWith(wbCommitAll.commit)
    }

    val wbLogic = new wbNode.Area {
      val wbMemAddr = this(cp.warpId) @@ this(wbPayload.addr)
      for (copyIdx <- 0 until copyCount; lane <- 0 until cp.threadNumPerWarp) {
        banks(copyIdx)(lane).write(
          address = wbMemAddr,
          data = this(wbPayload.value)(lane),
          enable = isFiring && this(wbPayload.mask)(lane),
          mask = this(wbPayload.strb)
        )
      }
    }

    val inNode, outNode = Node()
    inNode >-> outNode

    val readEn = inNode.isFiring
    for ((src, srcIdx) <- srcs.toSeq.zipWithIndex) {
      val readAddr = inNode(cp.warpId) @@ inNode(src.addr)
      val isZero = RegNextWhen(inNode(src.addr) === 0, readEn) init False
      for (lane <- 0 until cp.threadNumPerWarp) {
        val raw = banks(srcIdx)(lane).readSync(readAddr, enable = readEn)
        outNode(src.value, lane) := raw.andMask(!isZero)
      }
    }
  }
}
