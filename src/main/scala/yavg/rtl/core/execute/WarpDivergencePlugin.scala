package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.BundleAssign._
import yavg.rtl.lib.{CmdRsp, FlowSink}
import yavg.rtl.lib.pipeline.CtrlLink

/** Shared synchronous 1R1W stack statically partitioned across `partCount` contexts.
  *
  * `push` writes `(partId, data)` in 1 cycle; `pop` is a `CmdRsp` (`Stream`/`Stream`) that
  * decrements the partition pointer on `pop.cmd.fire` and returns the popped item via `pop.rsp`
  * one cycle later (with BRAM backpressure handled by `mem.streamReadSync`).
  * Callers must never fire `pop.cmd` and `push` for the same partition in the same cycle.
  */
class SharedStack[T <: Data](
    val dataType: HardType[T],
    val partCount: Int,
    val depth: Int
) extends Area {
  require(partCount >= 1 && depth >= 1, s"Invalid SharedStack(partCount=$partCount, depth=$depth)")

  val partIdWidth = log2Up(partCount)
  val depthIdxWidth = log2Up(depth)
  val occWidth = log2Up(depth + 1)
  val addrWidth = log2Up(partCount * depth)

  case class PushCmd() extends Bundle {
    val partId = UInt(partIdWidth bits)
    val data = dataType()
  }

  val mem = Mem(dataType, partCount * depth).addAttribute("syn_ramstyle", "block_ram")
  val occupancy = Vec.fill(partCount)(Reg(UInt(occWidth bits)) init 0)

  val push = FlowSink(PushCmd())
  val pop = CmdRsp(Stream(UInt(partIdWidth bits)), Stream(dataType))

  private def stackAddr(partId: UInt, localIdx: UInt): UInt = {
    val idx = localIdx.resize(depthIdxWidth)
    if (isPow2(depth)) partId @@ idx
    else {
      (partId.resize(addrWidth) * U(depth, addrWidth bits) + idx.resize(addrWidth))
        .resize(addrWidth)
    }
  }

  val popOcc = occupancy(pop.cmd.payload)
  val popCanFire = popOcc =/= 0
  when(pop.cmd.valid) { assert(popCanFire, "SharedStack underflow") }

  val popIdx = (popOcc - 1).resize(depthIdxWidth)
  val popAddr = pop.cmd.haltWhen(!popCanFire).translateWith(stackAddr(pop.cmd.payload, popIdx))
  pop.rsp << mem.streamReadSync(popAddr)

  when(pop.cmd.fire) {
    occupancy(pop.cmd.payload) := popOcc - 1
  }

  push.onFire { cmd =>
    when(pop.cmd.fire) {
      assert(pop.cmd.payload =/= cmd.partId, "SharedStack same-partition pop/push conflict")
    }
    val occ = occupancy(cmd.partId)
    val canPush = occ < depth
    assert(canPush, "SharedStack overflow")
    when(canPush) {
      mem.write(stackAddr(cmd.partId, occ), cmd.data)
      occupancy(cmd.partId) := occ + 1
    }
  }
}

class WarpDivergencePlugin(cp: YavgCoreParam) extends ExecutePlugin {

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq.empty

  object OPType extends SpinalEnum {
    val SPLIT, JOIN, PRED = newElement()
  }

  case class IpdomItem() extends Bundle {
    val nextPc = UInt(cp.pcWidth bits)
    val nextThreadMask = Bits(cp.threadNumPerWarp bits)
    val isLast = Bool()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    // Keep at most one divergence op per warp in flight, avoiding same-warp prep/op stack conflicts.
    decodeDefault(ScheduleService.earlyResume -> False)
    add(Yavg.SPLIT()).decode(op -> OPType.SPLIT)
    add(Yavg.JOIN()).decode(op -> OPType.JOIN)
    add(Yavg.PRED()).decode(op -> OPType.PRED)

    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)

    setup()
  }

  val logic = during build new Area {
    val ipdom = new SharedStack(IpdomItem(), cp.warpNum, cp.threadNumPerWarp)

    val inNode, outNode = Node()
    val prepCtrl, opCtrl = CtrlLink()

    inNode >> DecoupleL() >> prepCtrl >-> opCtrl >> DecoupleL() >> outNode
    outNode >> ForkL(false) >> Seq(pre.uwsNode, pre.wbNode)

    val nextPc = Payload(UInt(cp.pcWidth bits))
    val nextThreadMask, elseMask = Payload(Bits(cp.threadNumPerWarp bits))
    val isDvg = Payload(Bool())

    val prep = new prepCtrl.Area {
      val rs1Values = Vec.tabulate(cp.threadNumPerWarp)(this(RS1.value, _))
      val rs2Values = Vec.tabulate(cp.threadNumPerWarp)(this(RS2.value, _))
      val lastActiveThreadIdx = OHToUInt(OHMasking.last(this(cp.threadMask).asBools))
      val cond = rs1Values.map(_(0)).asBits

      private def assertActiveUniform[T <: Data](
          lanes: collection.Seq[T],
          expected: T,
          msg: String
      ): Unit = {
        when(down.isFiring) {
          for ((lane, i) <- lanes.zipWithIndex) {
            when(cp.threadMask(i)) { assert(lane === expected, msg) }
          }
        }
      }

      ipdom.pop.cmd.setIdle()
      this(nextPc) := cp.pc + cp.instrByte
      this(nextThreadMask).assignDontCare()
      this(elseMask).assignDontCare()
      this(isDvg).assignDontCare()

      switch(this(pre.op)) {
        is(OPType.SPLIT) {
          val thenTMask = cp.threadMask & cond
          val elseTMask = cp.threadMask & ~cond
          val hasThen = thenTMask.orR
          val hasElse = elseTMask.orR
          val elsePc = rs2Values(lastActiveThreadIdx).asUInt

          assertActiveUniform(rs2Values.map(_.asUInt), elsePc, "the branch's else target divaricated")

          this(isDvg) := hasThen && hasElse
          this(elseMask) := elseTMask
          this(nextThreadMask) := Mux(hasThen, thenTMask, elseTMask)
        }

        is(OPType.JOIN) {
          val joinDvg = rs1Values(lastActiveThreadIdx)(0)
          assertActiveUniform(rs1Values.map(_(0)), joinDvg, "the branch's join target divaricated")

          when(joinDvg) {
            put(ipdom.pop.cmd, synchronous = true)(_ := cp.warpId)
          }
          this(isDvg) := joinDvg
        }

        is(OPType.PRED) {
          val isNeg = this(Yavg.PRED().NEG)(0)
          val predCond = Mux(isNeg, ~cond, cond)
          val predTMask = cp.threadMask & predCond
          val fallbackTMask = rs2Values(lastActiveThreadIdx)(0 until cp.threadNumPerWarp)

          assertActiveUniform(
            rs2Values.map(_(0 until cp.threadNumPerWarp)),
            fallbackTMask,
            "pred fallback tmask divaricated"
          )
          when(down.isFiring) {
            assert(fallbackTMask.orR, "pred fallback tmask must be non-zero")
          }

          this(nextThreadMask) := Mux(predTMask.orR, predTMask, fallbackTMask)
        }
      }
    }

    val op = new opCtrl.Area {
      pre.uwsNode.payloads.clearAll(down)

      for (i <- 0 until cp.threadNumPerWarp) {
        this(RD.value, i).assignDontCare()
      }
      this(RD.strb).assignDontCare()

      val targetPc = UInt(cp.pcWidth bits)
      val targetMask = Bits(cp.threadNumPerWarp bits)
      targetPc := this(nextPc)
      targetMask := this(nextThreadMask)

      switch(this(pre.op)) {
        is(OPType.SPLIT) {
          RD.strb.setAll()
          for (i <- 0 until cp.threadNumPerWarp) {
            this(RD.value, i) := this(isDvg).asBits.resized
          }

          when(this(isDvg)) {
            val splitItem = IpdomItem().assign(
              nextPc = this(nextPc), nextThreadMask = this(elseMask), isLast = False
            )
            put(ipdom.push)(partId = cp.warpId, data = splitItem)
          }
        }

        is(OPType.JOIN) {
          when(this(isDvg)) {
            val topItem = get(ipdom.pop.rsp)
            when(!topItem.isLast) {
              val joinItem = IpdomItem().assign(
                nextPc = this(nextPc),
                nextThreadMask = topItem.nextThreadMask | cp.threadMask,
                isLast = True
              )
              put(ipdom.push)(partId = cp.warpId, data = joinItem)
            }
            targetPc := topItem.nextPc
            targetMask := topItem.nextThreadMask
          } otherwise {
            targetMask := cp.threadMask
          }
        }

        is(OPType.PRED) {}
      }

      pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := targetPc)
      pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := targetMask)
      pre.uwsNode.updateStalledWarps.setOne(cp.warpId)(_ := False)
    }
  }
}
