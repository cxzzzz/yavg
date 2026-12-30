package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.{FlowSink, StreamStack}
import yavg.rtl.lib.pipeline.CtrlLink



class WarpDivergencePlugin (cp:YavgCoreParam) extends ExecutePlugin {

  def headNodes = Seq(logic.inNode)
  def tailNodes = Seq[Node]()

  object OPType extends SpinalEnum{
    val SPLIT, JOIN, PRED = newElement()
  }

  case class IPDOMItem(pcWidth:Int, threadNum:Int) extends Bundle{
    val nextPC = UInt(pcWidth bits)
    val nextThreadMask = Bits(threadNum bits)
    val isLast = Bool()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(ScheduleService.earlyResume -> False)
    add(Yavg.SPLIT()).decode(op -> OPType.SPLIT)
    add(Yavg.JOIN()).decode(op -> OPType.JOIN)
    add(Yavg.PRED()).decode(op -> OPType.PRED)

    val uwsNode = host[ScheduleService].addUpdateWarpStatusNode()
    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)

    setup()
  }


  val logic = during build new Area {

    val ipdomStacks = Seq.fill(cp.warpNum)(new StreamStack(IPDOMItem(cp.pcWidth, cp.threadNumPerWarp), depth = cp.threadNumPerWarp))

    val inNode, prepNode, outNode = new Node
    val opCtrl = CtrlLink()

    inNode >> DecoupleL() >> prepNode >-> opCtrl >> DecoupleL() >> outNode >> ForkL(false) >> Seq(pre.uwsNode, pre.wbNode)

    val nextPc = Payload(UInt(cp.pcWidth bits))
    val nextThreadMask, elseMask = Payload(Bits(cp.threadNumPerWarp bits))
    val isDvg = Payload(Bool())

    // Precompute per-lane operand reductions before opCtrl so RS1/RS2 do not feed IPDOM stack logic.
    val prep = new prepNode.Area {
      val rs1Values = Vec((0 until cp.threadNumPerWarp).map(this(RS1.value, _)))
      val rs2Values = Vec((0 until cp.threadNumPerWarp).map(this(RS2.value, _)))
      val lastActiveThreadIdx = OHToUInt(OHMasking.last(this(cp.threadMask).asBools))
      val cond = rs1Values.map(_(0)).asBits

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
          val elsePC = rs2Values(lastActiveThreadIdx).asUInt

          when(this.isFiring) {
            for (i <- 0 until cp.threadNumPerWarp) {
              when(cp.threadMask(i)) {
                assert(rs2Values(i).asUInt === elsePC, "the branch's else target divaricated")
              }
            }
          }

          this(isDvg) := hasThen && hasElse
          this(elseMask) := elseTMask
          this(nextThreadMask) := Mux[Bits](hasThen, thenTMask, elseTMask)
        }

        is(OPType.JOIN) {
          val joinDvg = rs1Values(lastActiveThreadIdx)(0)
          when(this.isFiring) {
            for (i <- 0 until cp.threadNumPerWarp) {
              when(cp.threadMask(i)) {
                assert(rs1Values(i)(0) === joinDvg, "the branch's join target divaricated")
              }
            }
          }

          this(isDvg) := joinDvg
        }

        is(OPType.PRED) {
          val isNeg = this(Yavg.PRED().NEG)(0)
          val predCond = Mux(isNeg, ~cond, cond)
          val predTMask = cp.threadMask & predCond
          val fallbackTMask = rs2Values(lastActiveThreadIdx)(0 until cp.threadNumPerWarp)

          when(this.isFiring) {
            for (i <- 0 until cp.threadNumPerWarp) {
              when(cp.threadMask(i)) {
                assert(rs2Values(i)(0 until cp.threadNumPerWarp) === fallbackTMask, "pred fallback tmask divaricated")
              }
            }
            assert(fallbackTMask.orR, "pred fallback tmask must be non-zero")
          }

          this(nextThreadMask) := Mux(predTMask.orR, predTMask, fallbackTMask)
        }
      }
    }

    val op = new opCtrl.Area {
      val stackPush = FlowSink(IPDOMItem(cp.pcWidth, cp.threadNumPerWarp))
      val stackPushStream = stackPush.flow.toStream
      StreamDemux(stackPushStream, select = cp.warpId, portCount = cp.warpNum).lazyZip(ipdomStacks.map(_.io.push)).foreach(_ <> _)
      stackPush.onFire { _ =>
        assert(stackPushStream.fire, "stack push failed")
      }
      val stackPop = StreamMux(cp.warpId, ipdomStacks.map(_.io.pop))

      pre.uwsNode.payloads.clearAll(this.down)

      for (i <- 0 until cp.threadNumPerWarp) {
        this(RD.value, i).assignDontCare()
      }
      this(RD.strb).assignDontCare()

      switch(this(pre.op)) {
        is(OPType.SPLIT) {
          RD.strb.setAll()
          for (i <- 0 until cp.threadNumPerWarp) {
            this(RD.value, i) := this(isDvg).asBits.resized
          }

          put(stackPush, cond = this(isDvg)) { item =>
            item.nextPC := this(nextPc)
            item.isLast := False
            item.nextThreadMask := this(elseMask)
          }
          pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := this(nextPc))
          pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := this(nextThreadMask))
        }

        is(OPType.JOIN) {
          when(this(isDvg)) {
            val popitem = get(stackPop)
            put(stackPush, cond = !popitem.isLast) { item =>
              item.nextPC := this(nextPc)
              item.nextThreadMask := popitem.nextThreadMask | cp.threadMask
              item.isLast := True
            }
            pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := popitem.nextThreadMask)
            pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := popitem.nextPC)
          } otherwise {
            pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := cp.threadMask)
            pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := this(nextPc))
          }
        }

        is(OPType.PRED) {
          pre.uwsNode.updateActiveThreads.setOne(cp.warpId)(_ := this(nextThreadMask))
          pre.uwsNode.updateWarpPcs.setOne(cp.warpId)(_ := this(nextPc))
        }
      }

      pre.uwsNode.updateStalledWarps.setOne(cp.warpId)(_ := False)
    }
  }

}
