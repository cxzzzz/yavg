package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbCmd, BmbParameter, BmbSourceParameter}
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{FlowSink, StreamSink}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

class ReadOnlyCache(
    val param: CacheParam,
    val cpuParam: BmbParameter,
    val memDataWidth: Int
) extends Component {
  private val cpuDataWidth = cpuParam.access.dataWidth
  private val addrWidth = cpuParam.access.addressWidth
  private val cpuWordBytes = cpuDataWidth / 8
  private val memBeatBytes = memDataWidth / 8

  require(
    !cpuParam.access.canWrite && !cpuParam.access.allowBurst,
    "ReadOnlyCache requires a single-beat read-only CPU BMB port"
  )
  require(
    memDataWidth >= cpuDataWidth && isPow2(memDataWidth) && param.lineBits % memDataWidth == 0,
    s"memDataWidth ($memDataWidth) must be a power of 2 in [$cpuDataWidth, ${param.lineBits}] dividing lineBytes"
  )

  private val wordsPerBeat = memDataWidth / cpuDataWidth
  private val burstLen = param.lineBytes / memBeatBytes
  private val subWordWidth = log2Up(wordsPerBeat)
  private val beatWidth = log2Up(burstLen)
  private val byteOffWidth = log2Up(cpuWordBytes)

  val memParam = BmbAccessParameter(addrWidth, memDataWidth)
    .addSources(
      1,
      BmbSourceParameter(
        contextWidth = 0,
        lengthWidth = param.offsetWidth,
        alignment = BmbParameter.BurstAlignement.LENGTH,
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

  private val arrays = new Area {
    case class DataWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val set = UInt(param.setWidth bits)
      val beat = UInt(beatWidth bits)
      val data = Bits(memDataWidth bits)
    }
    val writeData = FlowSink(DataWrite())
    private val dataMems = Seq.fill(param.ways)(Mem(Bits(memDataWidth bits), param.sets * burstLen))

    writeData.onFire { w =>
      val writeAddr = w.set @@ w.beat
      for (way <- 0 until param.ways) {
        when(w.way === way) {
          dataMems(way).write(writeAddr, w.data)
        }
      }
    }

    case class TagWrite() extends Bundle {
      val way = UInt(param.wayWidth bits)
      val set = UInt(param.setWidth bits)
      val tag = UInt(param.tagWidth(addrWidth) bits)
    }
    val writeTag = FlowSink(TagWrite())
    private val validBits = Vec.fill(param.ways)(Reg(Bits(param.sets bits)) init 0)
    private val tagMems = Seq.fill(param.ways)(Mem(UInt(param.tagWidth(addrWidth) bits), param.sets))

    case class ReplHit() extends Bundle {
      val set = UInt(param.setWidth bits)
      val way = UInt(param.wayWidth bits)
    }
    val recordHit = FlowSink(ReplHit())
    private val repl = param.replacement.build(param.sets, param.ways)

    writeTag.onFire { w =>
      for (way <- 0 until param.ways) {
        when(w.way === way) {
          tagMems(way).write(w.set, w.tag)
          validBits(way)(w.set) := True
        }
      }
      repl.recordFill(w.set, w.way)
    }

    recordHit.onFire { h =>
      repl.recordHit(h.set, h.way)
    }

    def readValids(set: UInt): Bits =
      Vec.tabulate(param.ways)(w => validBits(w)(set)).asBits

    def readSync(set: UInt, beat: UInt, enable: Bool): (Vec[UInt], Vec[Bits]) = {
      val addr = set @@ beat
      val tags = Vec.tabulate(param.ways)(w => tagMems(w).readSync(set, enable = enable))
      val data = Vec.tabulate(param.ways)(w => dataMems(w).readSync(addr, enable = enable))
      (tags, data)
    }

    def selectVictim(set: UInt): UInt = repl.selectVictim(set)

    // Placed last in this Area so same-cycle invalidate overrides writeTag and recordHit.
    when(io.invalidate) {
      validBits.foreach(_ := 0)
      repl.clear()
    }
  }

  private def splitOffset(offset: UInt): (UInt, UInt, UInt) = {
    val beat = UInt(beatWidth bits)
    val subWord = UInt(subWordWidth bits)
    val byteOff = UInt(byteOffWidth bits)
    (beat, subWord, byteOff) := offset
    (beat, subWord, byteOff)
  }

  private val refillEngine = new Area {
    case class Cmd() extends Bundle {
      val address = UInt(addrWidth bits)
      val victimWay = UInt(param.wayWidth bits)
    }
    val cmd = StreamSink(Cmd())
    val rsp = Stream(Bits(cpuDataWidth bits))

    // 1-cycle halfPipe ensures mem requests start after any same-cycle invalidate on cmd.fire
    // and breaks the combinational ready path back into frontend.tagCheckCtrl.
    private val (reqCmd, rspCmd) = StreamFork2(cmd.stream.halfPipe(), synchronous = false)

    io.mem.cmd.translateFrom(reqCmd) { (cmd, req) =>
      val reqAddr = param.decodeAddr(req.address)
      cmd.setRead()
      cmd.fragment.assignSome(
        address = reqAddr.lineAddr @@ U(0, param.offsetWidth bits), length = U(param.lineBytes - 1), source = U(0)
      )
      cmd.last := True
    }

    private val rspCollector = new Area {
      private val beatCnt = Counter(burstLen)
      private val staleRefill = RegInit(False)
      private val refillWord = Reg(Bits(cpuDataWidth bits))
      private val rspOut = Stream(Bits(cpuDataWidth bits))

      io.mem.rsp.setBlocked()
      rspCmd.setBlocked()
      rspOut.setIdle()

      when(rspCmd.valid) {
        when(io.invalidate) {
          staleRefill := True
        }

        val rspAddr = param.decodeAddr(rspCmd.address)
        val (targetBeat, subWord, _) = splitOffset(rspAddr.offset)
        val rspBeat = beatCnt.value
        val targetBeatHit = rspBeat === targetBeat
        val targetWord = io.mem.rsp.data.subdivideIn(cpuDataWidth bits)(subWord)
        val isLast = beatCnt.willOverflowIfInc

        io.mem.rsp.ready := !isLast || rspOut.ready
        rspCmd.ready := io.mem.rsp.fire && isLast

        when(io.mem.rsp.valid && isLast) {
          rspOut.valid := True
          rspOut.payload := Mux(targetBeatHit, targetWord, refillWord)
        }

        when(io.mem.rsp.fire) {
          assert(io.mem.rsp.isSuccess, "ReadOnlyCache received BMB error response")
          assert(io.mem.rsp.last === isLast, "ReadOnlyCache refill burst length mismatch")
          arrays.writeData(way = rspCmd.victimWay, set = rspAddr.set, beat = rspBeat, data = io.mem.rsp.data)

          when(targetBeatHit) {
            refillWord := targetWord
          }
          beatCnt.increment()

          when(isLast) {
            when(!staleRefill && !io.invalidate) {
              arrays.writeTag(way = rspCmd.victimWay, set = rspAddr.set, tag = rspAddr.tag)
            }
            staleRefill := False
          }
        }
      }

      // 1-cycle halfPipe isolates array writes from the next frontend lookup and cuts cpu.rsp.ready -> mem.rsp.ready.
      rsp << rspOut.halfPipe()
    }
  }

  private val frontend = new PipelineArea {
    private val reqCmd = Payload(BmbCmd(cpuParam))
    private val lookupValids = Payload(Bits(param.ways bits))

    val lookupNode = Node()
    val tagCheckCtrl = CtrlLink()
    lookupNode >-> tagCheckCtrl

    val lookupStage = new lookupNode.Area {
      lookupNode.driveFrom(io.cpu.cmd) { (node, cmd) =>
        node(reqCmd) := cmd.fragment
        // Snapshot validBits alongside readSync so tagCheckCtrl stays invariant while halted during refill.
        node(lookupValids) := arrays.readValids(param.decodeAddr(cmd.address).set).andMask(!io.invalidate)
      }

      val addr = param.decodeAddr(this(reqCmd).address)
      val (beat, _, byteOff) = splitOffset(addr.offset)
      when(isFiring) {
        assert(byteOff === 0, "ReadOnlyCache requires word-aligned CPU addresses")
      }

      val (wayTags, wayData) = arrays.readSync(
        set = addr.set,
        beat = beat,
        enable = isFiring
      )
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val cmd = this(reqCmd)
      val addr = param.decodeAddr(cmd.address)
      val (_, subWord, _) = splitOffset(addr.offset)
      val valids = this(lookupValids)
      val wayHits = Vec.tabulate(param.ways)(w => valids(w) && lookupStage.wayTags(w) === addr.tag).asBits
      val hit = wayHits.orR
      val rspData = Bits(cpuDataWidth bits).assignDontCare()

      when(hit) {
        val wayWords = Vec.tabulate(param.ways) { w =>
          lookupStage.wayData(w).subdivideIn(cpuDataWidth bits)(subWord)
        }
        rspData := MuxOH(wayHits, wayWords)
        call(arrays.recordHit)(set = addr.set, way = OHToUInt(wayHits))
      } otherwise {
        val invalidMask = ~valids
        val victimWay =
          Mux(invalidMask =/= 0, OHToUInt(OHMasking.first(invalidMask)), arrays.selectVictim(addr.set))

        call(refillEngine.cmd)(address = cmd.address, victimWay = victimWay)
        rspData := joinStream(refillEngine.rsp, synchronous = true)
      }

      down.driveTo(io.cpu.rsp) { (rsp, _) =>
        rsp.setSuccess()
        rsp.fragment.assignSome(data = rspData, source = cmd.source, context = cmd.context)
        rsp.last := True
      }
    }
  }

  frontend.build()
}
