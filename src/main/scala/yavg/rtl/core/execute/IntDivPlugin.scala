package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.Counter
import spinal.lib.fsm._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService

case class IntDivParam(bitsPerCycle: Int = 2) {
  require(bitsPerCycle > 0, "IntDiv bitsPerCycle must be positive")
  require(32 % bitsPerCycle == 0, "IntDiv bitsPerCycle must divide 32")
  def iterCount: Int = 32 / bitsPerCycle
}

/** Iterative multi-cycle RV32M integer divider/remainder unit.
  *
  * Processes `dp.bitsPerCycle` restoring-division bits per cycle across all
  * warp lanes using a SpinalHDL `StateMachine` and `Counter` inside a
  * `CtrlLink`.
  */
class IntDivPlugin(cp: YavgCoreParam, dp: IntDivParam = IntDivParam())
    extends ExecutePlugin {
  require(cp.xlen == 32, "IntDivPlugin currently supports RV32 only")

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq.empty

  object OPType extends SpinalEnum {
    val NONE, DIV, DIVU, REM, REMU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(op -> OPType.NONE)
    add(Yavg.DIV()).decode(op -> OPType.DIV)
    add(Yavg.DIVU()).decode(op -> OPType.DIVU)
    add(Yavg.REM()).decode(op -> OPType.REM)
    add(Yavg.REMU()).decode(op -> OPType.REMU)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area {
    val inNode, outNode = new Node()
    val divCtrl = CtrlLink()
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >> divCtrl >-> outNode
    outNode >> ForkL(synchronous = false) >> Seq(wbNode, rwNode)

    val rw = new rwNode.Area {
      this(rwNode.updatePC).setIdle()
    }

    def divStep(
        dividendIn: UInt,
        divisorIn: UInt,
        quotientIn: UInt,
        remainderIn: UInt
    ): (UInt, UInt, UInt) = {
      val shiftedRemainder =
        (remainderIn(31 downto 0).asBits ## dividendIn(31)).asUInt
      val divisorExt = divisorIn.resize(33)
      val canSubtract = shiftedRemainder >= divisorExt
      val dividendOut = (dividendIn(30 downto 0).asBits ## False).asUInt
      val quotientOut = (quotientIn(30 downto 0).asBits ## canSubtract).asUInt
      val remainderOut =
        Mux(canSubtract, shiftedRemainder - divisorExt, shiftedRemainder)
      (dividendOut, quotientOut, remainderOut)
    }

    val execute = new divCtrl.Area {
      val dividendReg = Vec.fill(cp.threadNumPerWarp)(Reg(UInt(32 bits)))
      val divisorReg = Vec.fill(cp.threadNumPerWarp)(Reg(UInt(32 bits)))
      val quotientReg = Vec.fill(cp.threadNumPerWarp)(Reg(UInt(32 bits)))
      val remainderReg = Vec.fill(cp.threadNumPerWarp)(Reg(UInt(33 bits)))
      val iterCnt = Counter(dp.iterCount)

      val op = this(pre.op)
      val signedOp = op === OPType.DIV || op === OPType.REM

      this(RD.strb).setAll()
      for (i <- 0 until cp.threadNumPerWarp) {
        val rs1 = this(RS1.value, i)
        val rs2 = this(RS2.value, i)
        val rs1Neg = rs1.msb
        val rs2Neg = rs2.msb
        val divByZero = rs2 === 0
        val overflow =
          signedOp && rs1 === B"32'h80000000" && rs2 === B"32'hFFFFFFFF"
        val quotientNeg = signedOp && (rs1Neg ^ rs2Neg)
        val remainderNeg = signedOp && rs1Neg

        switch(op) {
          is(OPType.DIV) {
            val signedQuotient = Mux(
              quotientNeg,
              (U(0, 32 bits) - quotientReg(i)).asBits,
              quotientReg(i).asBits
            )
            this(RD.value, i) := Mux(
              divByZero,
              B"32'hFFFFFFFF",
              Mux(overflow, B"32'h80000000", signedQuotient)
            )
          }
          is(OPType.DIVU) {
            this(RD.value, i) := Mux(
              divByZero,
              B"32'hFFFFFFFF",
              quotientReg(i).asBits
            )
          }
          is(OPType.REM) {
            val signedRemainder = Mux(
              remainderNeg,
              (U(0, 32 bits) - remainderReg(i)(31 downto 0)).asBits,
              remainderReg(i)(31 downto 0).asBits
            )
            this(RD.value, i) := Mux(
              divByZero,
              rs1,
              Mux(overflow, B"32'h0", signedRemainder)
            )
          }
          is(OPType.REMU) {
            this(RD.value, i) := Mux(
              divByZero,
              rs1,
              remainderReg(i)(31 downto 0).asBits
            )
          }
          default {
            this(RD.value, i).assignDontCare()
          }
        }
      }

      val fsm = new StateMachine {
        val idle = new State with EntryPoint
        val compute = new State
        val finish = new State

        idle.whenIsActive {
          when(isValid) {
            haltIt()
            for (i <- 0 until cp.threadNumPerWarp) {
              val rs1U = divCtrl(RS1.value, i).asUInt
              val rs2U = divCtrl(RS2.value, i).asUInt
              dividendReg(i) := Mux(signedOp && rs1U.msb, U(0, 32 bits) - rs1U, rs1U)
              divisorReg(i) := Mux(signedOp && rs2U.msb, U(0, 32 bits) - rs2U, rs2U)
              quotientReg(i) := 0
              remainderReg(i) := 0
            }
            iterCnt.clear()
            goto(compute)
          }
        }

        compute.whenIsActive {
          haltIt()
          for (i <- 0 until cp.threadNumPerWarp) {
            var d = dividendReg(i)
            var q = quotientReg(i)
            var r = remainderReg(i)
            for (_ <- 0 until dp.bitsPerCycle) {
              val (dNext, qNext, rNext) = divStep(d, divisorReg(i), q, r)
              d = dNext
              q = qNext
              r = rNext
            }
            dividendReg(i) := d
            quotientReg(i) := q
            remainderReg(i) := r
          }
          iterCnt.increment()
          when(iterCnt.willOverflow) {
            goto(finish)
          }
        }

        finish.whenIsActive {
          when(divCtrl.down.isFiring) {
            goto(idle)
          }
        }
      }
    }
  }
}
