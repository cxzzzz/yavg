package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbCmd, BmbParameter, BmbSourceParameter}
import spinal.lib.misc.pipeline.{Builder, Node, Payload, StageLink}
import yavg.rtl.lib.pipeline.CtrlLink

class ReadOnlyCache(
    val param: CacheParam,
    val cpuParam: BmbParameter,
    val memDataWidth: Int
) extends Component {
  private val cpuDataWidth = cpuParam.access.dataWidth
  private val addrWidth = cpuParam.access.addressWidth
  private val cpuWordBytes = cpuDataWidth / 8
  private val memBeatBytes = memDataWidth / 8

  require(cpuParam.access.canRead && !cpuParam.access.canWrite, "ReadOnlyCache requires a read-only CPU BMB port")
  require(!cpuParam.access.allowBurst, "ReadOnlyCache CPU port only supports single-beat reads")
  require(cpuDataWidth >= 8 && isPow2(cpuDataWidth), s"cpuDataWidth ($cpuDataWidth) must be a power of 2 >= 8")
  require(memDataWidth >= cpuDataWidth && isPow2(memDataWidth), s"memDataWidth ($memDataWidth) must be a power of 2 >= cpuDataWidth ($cpuDataWidth)")
  require((param.lineBytes * 8) >= memDataWidth && (param.lineBytes * 8) % memDataWidth == 0, s"lineBytes (${param.lineBytes}) must be a multiple of memBeatBytes ($memBeatBytes)")
  require(param.lineBytes >= cpuWordBytes * 2, s"lineBytes (${param.lineBytes}) must hold at least 2 CPU words ($cpuWordBytes B each)")
  require(addrWidth > param.lineOffsetWidth + param.indexWidth, s"addrWidth ($addrWidth) must exceed lineOffsetWidth + indexWidth")

  private val wordsPerBeat = memDataWidth / cpuDataWidth
  private val burstLen = param.lineBytes / memBeatBytes
  private val subWordWidth = log2Up(wordsPerBeat)
  private val beatIdxWidth = log2Up(burstLen)
  private val dataAddrWidth = param.indexWidth + beatIdxWidth
  private val tagWidth = addrWidth - param.indexWidth - param.lineOffsetWidth
  private val wordAlignShift = log2Up(cpuWordBytes)
  private val beatAlignShift = log2Up(memBeatBytes)

  val memParam = BmbAccessParameter(addrWidth, memDataWidth)
    .addSources(
      burstLen,
      BmbSourceParameter(
        contextWidth = 0,
        lengthWidth = beatAlignShift,
        canWrite = false,
        canMask = false,
        maximumPendingTransaction = 1
      )
    )
    .toBmbParameter()

  val io = new Bundle {
    val cpu = slave(Bmb(cpuParam))
    val mem = master(Bmb(memParam))
    val invalidate = in Bool ()
  }

  private case class DecodedAddr() extends Bundle {
    val tag = UInt(tagWidth bits)
    val setIdx = UInt(param.indexWidth bits)
    val beatIdx = UInt(beatIdxWidth bits)
    val subWord = UInt(subWordWidth bits)
    val byteOff = UInt(wordAlignShift bits)
  }

  private def decodeAddr(addr: UInt): DecodedAddr = {
    val d = DecodedAddr()
    (d.tag, d.setIdx, d.beatIdx, d.subWord, d.byteOff) := addr
    d
  }

  private object RefillPort {
    case class Cmd() extends Bundle {
      val address = UInt(addrWidth bits)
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
      io.mem.cmd.setIdle()
      reqCmd.setBlocked()

      when(reqCmd.valid) {
        val reqAddr = decodeAddr(reqCmd.address)
        io.mem.cmd.valid := True
        io.mem.cmd.setRead()
        io.mem.cmd.address := reqAddr.tag @@ reqAddr.setIdx @@ beatCnt.value @@ U(0, beatAlignShift bits)
        io.mem.cmd.length := memBeatBytes - 1
        io.mem.cmd.source := beatCnt.value
        io.mem.cmd.last := True
        reqCmd.ready := io.mem.cmd.ready && beatCnt.willOverflowIfInc

        when(io.mem.cmd.fire) {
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

        val rspAddr = decodeAddr(rspCmd.address)
        val rspBeat = io.mem.rsp.source
        val targetBeatHit = rspBeat === rspAddr.beatIdx
        val targetWord = io.mem.rsp.data.subdivideIn(cpuDataWidth bits)(rspAddr.subWord)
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
          dataWrite.addr := rspAddr.setIdx @@ rspBeat
          dataWrite.data := io.mem.rsp.data

          when(targetBeatHit) {
            refillWord := targetWord
          }
          beatCnt.increment()

          when(isLast) {
            tagWrite.valid := !staleRefill && !io.invalidate
            tagWrite.way := rspCmd.victimWay
            tagWrite.setIdx := rspAddr.setIdx
            tagWrite.tag := rspAddr.tag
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

    private val reqCmd = Payload(BmbCmd(cpuParam))
    private val lookupValids = Payload(Bits(param.ways bits))

    val lookupNode = Node()
    val tagCheckCtrl = CtrlLink()
    val lookupLink = StageLink(lookupNode, tagCheckCtrl.up)

    val lookupStage = new lookupNode.Area {
      lookupNode.driveFrom(io.cpu.cmd) { (node, cmd) =>
        node(reqCmd) := cmd.fragment
        // Snapshot validBits alongside readSync so tagCheckCtrl stays invariant while halted during refill.
        node(lookupValids) := Mux(io.invalidate, B(0, param.ways bits), arrays.readValids(decodeAddr(cmd.address).setIdx))
      }

      val addr = decodeAddr(this(reqCmd).address)
      when(isFiring) {
        assert(io.cpu.cmd.isRead, "ReadOnlyCache CPU port only supports reads")
        assert(io.cpu.cmd.last, "ReadOnlyCache CPU port only supports single-beat reads")
        assert(addr.byteOff === 0, "ReadOnlyCache requires word-aligned CPU addresses")
      }

      val (wayTags, wayBeats) = arrays.readSync(
        setIdx = addr.setIdx,
        beat = addr.beatIdx,
        enable = isFiring
      )
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val cmd = this(reqCmd)
      val addr = decodeAddr(cmd.address)
      val valids = this(lookupValids)
      val wayHits = Vec.tabulate(param.ways)(w => valids(w) && lookupStage.wayTags(w) === addr.tag).asBits
      val hit = wayHits.orR
      val isMiss = !hit

      val wayWords = Vec.tabulate(param.ways) { w =>
        lookupStage.wayBeats(w).subdivideIn(cpuDataWidth bits)(addr.subWord)
      }
      val hitData = MuxOH(wayHits, wayWords)
      val hitWay = OHToUInt(wayHits)

      val invalidMask = ~valids
      val victimWay = Mux(invalidMask =/= 0, OHToUInt(OHMasking.first(invalidMask)), arrays.selectVictim(addr.setIdx))

      val refillReq = forkStream(cond = isMiss, synchronous = false)
      refill.cmd.translateFrom(refillReq) { (rCmd, _) =>
        rCmd.address := cmd.address
        rCmd.victimWay := victimWay
      }
      val refillWord = joinStream(refill.rsp, cond = isMiss, synchronous = true)

      tagCheckCtrl.down.driveTo(io.cpu.rsp) { (rsp, _) =>
        rsp.setSuccess()
        rsp.data := Mux(hit, hitData, refillWord)
        rsp.source := cmd.source
        rsp.context := cmd.context
        rsp.last := True
      }

      when(down.isFiring && hit) {
        replHit.valid := True
        replHit.setIdx := addr.setIdx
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
