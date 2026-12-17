package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Builder, Node, Payload, StageLink}
import yavg.rtl.lib.bus.{CoreMemBus, CoreMemBusConfig}
import yavg.rtl.lib.pipeline.CtrlLink

class ReadOnlyCache[FT <: Data, TT <: Data](
    val param: CacheParam,
    val cpuConfig: CoreMemBusConfig[FT, TT],
    val memDataWidth: Int
) extends Component {
  private val cpuDataWidth = cpuConfig.dataWidth
  private val addrWidth = cpuConfig.addrWidth
  private val cpuWordBytes = cpuDataWidth / 8
  private val memBeatBytes = memDataWidth / 8

  require(cpuDataWidth >= 8 && isPow2(cpuDataWidth), s"cpuDataWidth ($cpuDataWidth) must be a power of 2 >= 8")
  require(memDataWidth >= cpuDataWidth && isPow2(memDataWidth), s"memDataWidth ($memDataWidth) must be a power of 2 >= cpuDataWidth ($cpuDataWidth)")
  require((param.lineBytes * 8) >= memDataWidth && (param.lineBytes * 8) % memDataWidth == 0, s"lineBytes (${param.lineBytes}) must be a multiple of memBeatBytes ($memBeatBytes)")
  require(param.lineBytes >= cpuWordBytes * 2, s"lineBytes (${param.lineBytes}) must hold at least 2 CPU words ($cpuWordBytes B each)")
  require(addrWidth > param.lineOffsetWidth + param.indexWidth, s"addrWidth ($addrWidth) must exceed lineOffsetWidth + indexWidth")

  private val wordsPerLine = param.lineBytes / cpuWordBytes
  private val wordsPerBeat = memDataWidth / cpuDataWidth
  private val burstLen = param.lineBytes / memBeatBytes
  private val wordOffsetWidth = log2Up(wordsPerLine)
  private val subWordWidth = log2Up(wordsPerBeat)
  private val beatIdxWidth = log2Up(burstLen)
  private val dataAddrWidth = param.indexWidth + beatIdxWidth
  private val tagWidth = addrWidth - param.indexWidth - param.lineOffsetWidth
  private val wordAlignShift = log2Up(cpuWordBytes)
  private val beatAlignShift = log2Up(memBeatBytes)

  val memConfig = CoreMemBusConfig(
    dataWidth = memDataWidth,
    addrWidth = addrWidth,
    flagsGen = NoData,
    tagGen = UInt((beatIdxWidth max 1) bits)
  )

  val io = new Bundle {
    val cpu = slave(CoreMemBus(cpuConfig))
    val mem = master(CoreMemBus(memConfig))
    val invalidate = in Bool ()
  }

  private object RefillPort {
    case class Cmd() extends Bundle {
      val tag = UInt(tagWidth bits)
      val setIdx = UInt(param.indexWidth bits)
      val wordOffset = UInt(wordOffsetWidth bits)
      val victimWay = UInt(param.wayWidth bits)
    }
  }

  private class RefillPort extends Bundle {
    val cmd = Stream(RefillPort.Cmd())
    val rsp = Stream(Bits(cpuDataWidth bits))
    def >>(that: RefillPort): Unit = {
      cmd >> that.cmd
      rsp << that.rsp
    }
  }

  private class CacheArrays extends Area {
    case class DataWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val addr = UInt(dataAddrWidth bits)
      val data = Bits(memDataWidth bits)
    }
    case class TagWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val setIdx = UInt(param.indexWidth bits)
      val tag = UInt(tagWidth bits)
    }
    case class ReplHit() extends Bundle {
      val setIdx = UInt(param.indexWidth bits)
      val way = UInt(param.wayWidth bits)
    }

    val dataWrite = Flow(DataWrite())
    val tagWrite = Flow(TagWrite())
    val replHit = Flow(ReplHit())

    private val validBits = Vec.fill(param.ways)(Reg(Bits(param.setCount bits)) init 0)
    private val tagMems = Seq.fill(param.ways)(Mem(UInt(tagWidth bits), param.setCount))
    private val dataMems = Seq.fill(param.ways)(Mem(Bits(memDataWidth bits), param.setCount * burstLen))
    private val repl = param.replacement.build(param.setCount, param.ways)

    def readValids(setIdx: UInt): Bits =
      Vec.tabulate(param.ways)(w => validBits(w)(setIdx)).asBits

    def readSync(setIdx: UInt, beat: UInt, enable: Bool): (Vec[UInt], Vec[Bits]) = {
      val addr = setIdx @@ beat
      val tags = Vec.tabulate(param.ways)(w => tagMems(w).readSync(setIdx, enable = enable))
      val beats = Vec.tabulate(param.ways)(w => dataMems(w).readSync(addr, enable = enable))
      (tags, beats)
    }

    def selectVictim(setIdx: UInt): UInt = repl.selectVictim(setIdx)

    when(dataWrite.valid) {
      for (w <- 0 until param.ways) {
        when(dataWrite.way === w) {
          dataMems(w).write(dataWrite.addr, dataWrite.data)
        }
      }
    }

    when(tagWrite.valid) {
      for (w <- 0 until param.ways) {
        when(tagWrite.way === w) {
          tagMems(w).write(tagWrite.setIdx, tagWrite.tag)
          validBits(w)(tagWrite.setIdx) := True
        }
      }
      repl.recordFill(tagWrite.setIdx, tagWrite.way)
    }

    when(replHit.valid) {
      repl.recordHit(replHit.setIdx, replHit.way)
    }

    // Placed last in this Area so same-cycle invalidate overrides tagWrite and replHit.
    when(io.invalidate) {
      validBits.foreach(_ := 0)
      repl.clear()
    }
  }
  private val arrays = new CacheArrays

  private val refillEngine = new Area {
    val refill = new RefillPort
    val dataWrite = Flow(arrays.DataWrite())
    val tagWrite = Flow(arrays.TagWrite())

    // 1-cycle halfPipe ensures mem requests start after any same-cycle invalidate on cmd.fire
    // and breaks the combinational ready path back into frontend.tagCheckCtrl.
    private val (reqCmd, rspCmd) = StreamFork2(refill.cmd.halfPipe(), synchronous = false)

    private val reqEmitter = new Area {
      private val beatCnt = Counter(burstLen)
      io.mem.req.setIdle()
      reqCmd.setBlocked()

      when(reqCmd.valid) {
        io.mem.req.valid := True
        io.mem.req.write := False
        io.mem.req.data := 0
        io.mem.req.mask.setAll()
        io.mem.req.address := reqCmd.tag @@ reqCmd.setIdx @@ beatCnt.value @@ U(0, beatAlignShift bits)
        io.mem.req.tag := beatCnt.value.resized
        reqCmd.ready := io.mem.req.ready && beatCnt.willOverflowIfInc

        when(io.mem.req.fire) {
          beatCnt.increment()
        }
      }
    }

    private val rspCollector = new Area {
      private val beatCnt = Counter(burstLen)
      private val staleRefill = RegInit(False)
      private val refillWord = Reg(Bits(cpuDataWidth bits))
      private val rspOut = Stream(Bits(cpuDataWidth bits))

      dataWrite.setIdle()
      tagWrite.setIdle()
      io.mem.rsp.setBlocked()
      rspCmd.setBlocked()
      rspOut.setIdle()

      when(rspCmd.valid) {
        when(io.invalidate) {
          staleRefill := True
        }

        val rspBeat = io.mem.rsp.tag(0, beatIdxWidth bits)
        val targetBeatHit = rspBeat === rspCmd.wordOffset(subWordWidth, beatIdxWidth bits)
        val targetWord = io.mem.rsp.data.subdivideIn(cpuDataWidth bits)(rspCmd.wordOffset(0, subWordWidth bits))
        val isLast = beatCnt.willOverflowIfInc

        io.mem.rsp.ready := !isLast || rspOut.ready
        rspCmd.ready := io.mem.rsp.fire && isLast

        when(io.mem.rsp.valid && isLast) {
          rspOut.valid := True
          rspOut.payload := Mux(targetBeatHit, targetWord, refillWord)
        }

        when(io.mem.rsp.fire) {
          dataWrite.valid := True
          dataWrite.way := rspCmd.victimWay
          dataWrite.addr := rspCmd.setIdx @@ rspBeat
          dataWrite.data := io.mem.rsp.data

          when(targetBeatHit) {
            refillWord := targetWord
          }
          beatCnt.increment()

          when(isLast) {
            tagWrite.valid := !staleRefill && !io.invalidate
            tagWrite.way := rspCmd.victimWay
            tagWrite.setIdx := rspCmd.setIdx
            tagWrite.tag := rspCmd.tag
            staleRefill := False
          }
        }
      }

      // 1-cycle halfPipe isolates array writes from the next frontend lookup and cuts cpu.rsp.ready -> mem.rsp.ready.
      refill.rsp << rspOut.halfPipe()
    }
  }

  private val frontend = new Area {
    val refill = new RefillPort
    val replHit = Flow(arrays.ReplHit())
    replHit.setIdle()

    private val reqTag = Payload(UInt(tagWidth bits))
    private val reqSetIdx = Payload(UInt(param.indexWidth bits))
    private val reqWordOffset = Payload(UInt(wordOffsetWidth bits))
    private val reqCpuTag = Payload(cloneOf(cpuConfig.tagGen))
    private val lookupValids = Payload(Bits(param.ways bits))

    val lookupNode = Node()
    val tagCheckCtrl = CtrlLink()
    val lookupLink = StageLink(lookupNode, tagCheckCtrl.up)

    val lookupStage = new lookupNode.Area {
      lookupNode.driveFrom(io.cpu.req) { (node, req) =>
        val setIdx = req.address(param.lineOffsetWidth, param.indexWidth bits)
        val wordOff = req.address(wordAlignShift, wordOffsetWidth bits)
        node(reqTag) := req.address(param.lineOffsetWidth + param.indexWidth, tagWidth bits)
        node(reqSetIdx) := setIdx
        node(reqWordOffset) := wordOff
        node(reqCpuTag) := req.tag
        // Snapshot validBits alongside readSync so tagCheckCtrl stays invariant while halted during refill.
        node(lookupValids) := Mux(io.invalidate, B(0, param.ways bits), arrays.readValids(setIdx))
      }

      when(isFiring) {
        assert(!io.cpu.req.write, "ReadOnlyCache does not support write requests")
        assert(
          io.cpu.req.address(0, wordAlignShift bits) === 0,
          "ReadOnlyCache requires word-aligned CPU addresses"
        )
      }

      val (wayTags, wayBeats) = arrays.readSync(
        setIdx = this(reqSetIdx),
        beat = this(reqWordOffset)(subWordWidth, beatIdxWidth bits),
        enable = isFiring
      )
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val valids = this(lookupValids)
      val setIdx = this(reqSetIdx)
      val wordOff = this(reqWordOffset)
      val wayHits = Vec.tabulate(param.ways)(w => valids(w) && lookupStage.wayTags(w) === this(reqTag)).asBits
      val hit = wayHits.orR
      val isMiss = !hit

      val wayWords = Vec.tabulate(param.ways) { w =>
        lookupStage.wayBeats(w).subdivideIn(cpuDataWidth bits)(wordOff(0, subWordWidth bits))
      }
      val hitData = MuxOH(wayHits, wayWords)
      val hitWay = OHToUInt(wayHits)

      val invalidMask = ~valids
      val victimWay = Mux(invalidMask =/= 0, OHToUInt(OHMasking.first(invalidMask)), arrays.selectVictim(setIdx))

      val refillReq = forkStream(cond = isMiss, synchronous = false)
      refill.cmd.translateFrom(refillReq) { (cmd, _) =>
        cmd.tag := this(reqTag)
        cmd.setIdx := setIdx
        cmd.wordOffset := wordOff
        cmd.victimWay := victimWay
      }
      val refillWord = joinStream(refill.rsp, cond = isMiss, synchronous = true)

      tagCheckCtrl.down.driveTo(io.cpu.rsp) { (rsp, _) =>
        rsp.data := Mux(hit, hitData, refillWord)
        rsp.tag := this(reqCpuTag)
      }

      when(down.isFiring && hit) {
        replHit.valid := True
        replHit.setIdx := setIdx
        replHit.way := hitWay
      }
    }
  }

  frontend.refill >> refillEngine.refill
  arrays.dataWrite << refillEngine.dataWrite
  arrays.tagWrite << refillEngine.tagWrite
  arrays.replHit << frontend.replHit
  Builder(frontend.lookupLink, frontend.tagCheckCtrl)
}
