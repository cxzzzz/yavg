package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbParameter, BmbRsp}
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea, PipelineEndpoint}

/** Non-blocking read-only cache with MSHR refills, wakeup replay, and drain-before-invalidate.
  *
  * Upstream CPU contract: at most 1 in-flight transaction per BMB `source` (standard BMB cross-source
  * OOO, enforced via hardware assertion). Supports wider memory beats (`memDataWidth >= cpuDataWidth`).
  */
class ReadOnlyCache(
    val param: CacheParam,
    val cpuParam: BmbParameter,
    val memDataWidth: Int,
    val mshrCount: Int = 2,
    val waitCount: Int = 4
) extends Component {
  require(
    !cpuParam.access.canWrite && !cpuParam.access.allowBurst,
    "ReadOnlyCache requires a single-beat read-only CPU BMB port"
  )

  private val layout =
    CacheLayout(param, cpuParam.access.addressWidth, beatBits = memDataWidth, wordBits = cpuParam.access.dataWidth)
  private val mshrEngine = new MshrRefillEngine(layout, cpuParam, mshrCount, waitCount)

  val memParam: BmbParameter = mshrEngine.memParam

  val io = new Bundle {
    val cpu = slave(Bmb(cpuParam))
    val mem = master(Bmb(memParam))
    val invalidate = slave(Event)
  }

  private val arrays = new CacheArrays(layout, withMask = false)
  private val rspPipe = Stream(Fragment(BmbRsp(cpuParam)))

  arrays.writeData << mshrEngine.writeData
  arrays.writeTag << mshrEngine.writeTag
  arrays.invalidateWay << mshrEngine.invalidateWay

  private val frontend = new PipelineArea {
    private val req = Payload(mshrEngine.ReplayReq())
    private val lookupValids = Payload(Bits(layout.ways bits))

    val replayNode = Node()
    val cpuCtrl, lookupCtrl, tagCheckCtrl = CtrlLink()
    Seq[PipelineEndpoint](replayNode, cpuCtrl) >>
      ArbiterL(Some(StreamArbiterFactory().lowerFirst.noLock)) >>
      lookupCtrl >-> tagCheckCtrl
    tagCheckCtrl.down.ready := True

    replayNode.driveFrom(mshrEngine.replay) { (n, r) =>
      n(req) := r
    }

    cpuCtrl.up.driveFrom(io.cpu.cmd) { (n, c) =>
      n(req).assign(address = c.address, source = c.source, context = c.context)
    }

    val cpuStage = new cpuCtrl.Area {
      val addr = layout.decodeAddr(this(req).address)
      val tagCheckAddr = layout.decodeAddr(tagCheckCtrl(req).address)

      // Conservative local admission guarantees tagCheckStage never stalls on mshrEngine.push.
      val tagCheckMayMiss = tagCheckCtrl.isValid
      val need = Mux(tagCheckMayMiss, U(2), U(1))
      val needWays = Mux(tagCheckMayMiss && tagCheckAddr.set === addr.set, U(2), U(1))
      val knownSecondary = mshrEngine.hasActiveLine(addr.lineAddr)
      val canAdmit = mshrEngine.freeWaitCount >= need && (knownSecondary || (
        mshrEngine.freeMshrCount >= need &&
          mshrEngine.freeCmdCount >= need &&
          CountOne(~mshrEngine.reservedWays(addr.set)) >= needWays
      ))

      haltWhen(io.invalidate.valid || !canAdmit)

      when(io.cpu.cmd.fire) {
        assert(addr.byte === 0, "ReadOnlyCache requires word-aligned CPU addresses")
        if (cpuParam.access.lengthWidth > 0) {
          assert(io.cpu.cmd.length === layout.wordBytes - 1, "ReadOnlyCache requires full-word CPU transfers")
        }
      }
    }

    val lookupStage = new lookupCtrl.Area {
      val addr = layout.decodeAddr(this(req).address)

      haltWhen(mshrEngine.isWritingSet(addr.set))

      this(lookupValids) := arrays.lookupValids(addr.set)

      val (wayTags, wayData) = arrays.readSync(set = addr.set, beat = addr.beat, enable = down.isFiring)
    }

    val tagCheckStage = new tagCheckCtrl.Area {
      val cur = this(req)
      val addr = layout.decodeAddr(cur.address)
      val valids = this(lookupValids)
      val wayHits =
        Vec.tabulate(layout.ways)(w => valids(w) && lookupStage.wayTags(w) === addr.tag).asBits
      val hit = wayHits.orR

      rspPipe.setIdle()

      when(isValid) {
        assert(
          !mshrEngine.hasActiveSource(cur.source),
          "ReadOnlyCache requires at most 1 in-flight transaction per BMB source"
        )
      }

      when(hit) {
        val hitWord = MuxOH(wayHits, lookupStage.wayData).subdivideIn(layout.wordBits bits)(addr.word)
        put(rspPipe, synchronous = true) { dst =>
          dst.setSuccess()
          dst.fragment.assignSome(data = hitWord, source = cur.source, context = cur.context)
          dst.last := True
        }
        put(arrays.recordHit)(set = addr.set, way = OHToUInt(wayHits))
      } otherwise {
        val victimWay = arrays.selectVictim(addr.set, mshrEngine.reservedWays(addr.set))
        put(mshrEngine.push)(address = cur.address, victimWay = victimWay, source = cur.source, context = cur.context)
      }
    }
  }

  private val cacheIdle = !frontend.tagCheckCtrl.isValid && !mshrEngine.busy
  io.invalidate.ready := cacheIdle
  arrays.invalidate := io.invalidate.fire
  io.mem << mshrEngine.mem
  io.cpu.rsp << rspPipe.s2mPipe()

  frontend.build()

  assert(
    !(frontend.lookupCtrl.down.isFiring && mshrEngine.writeData.fire &&
      frontend.lookupStage.addr.set === mshrEngine.writeData.payload.set),
    "ReadOnlyCache lookup readSync must not overlap same-set refill array writes"
  )
}
