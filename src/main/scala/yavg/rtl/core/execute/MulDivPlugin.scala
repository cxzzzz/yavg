package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService

case class MulDivParam(stages: Int = 8) {
  require(stages > 0, "MulDiv pipeline must have at least one compute stage")
  require(32 % stages == 0, "MulDiv pipeline stages must divide 32 for now")
}

class MulDivPlugin(cp: YavgCoreParam, mp: MulDivParam = MulDivParam()) extends ExecutePlugin {
  require(cp.xlen == 32, "MulDivPlugin currently supports RV32 only")

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum {
    val NONE, MUL, MULH, MULHSU, MULHU, DIV, DIVU, REM, REMU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(op -> OPType.NONE)
    add(Yavg.MUL()).decode(op -> OPType.MUL)
    add(Yavg.MULH()).decode(op -> OPType.MULH)
    add(Yavg.MULHSU()).decode(op -> OPType.MULHSU)
    add(Yavg.MULHU()).decode(op -> OPType.MULHU)
    add(Yavg.DIV()).decode(op -> OPType.DIV)
    add(Yavg.REM()).decode(op -> OPType.REM)
    add(Yavg.DIVU()).decode(op -> OPType.DIVU)
    add(Yavg.REMU()).decode(op -> OPType.REMU)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area {
    val inNode = new Node()
    val pipeNodes = Seq.fill(mp.stages + 2)(new Node())
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >-> pipeNodes.head
    pipeNodes.sliding(2).foreach { case Seq(up, down) => up >-> down }
    pipeNodes.last >> ForkL(synchronous = false) >> Seq(wbNode, rwNode)

    val mulResult = Payload(Vec(Bits(32 bits), cp.threadNumPerWarp))
    val divisor = Payload(Vec(UInt(32 bits), cp.threadNumPerWarp))
    val originalDividend = Payload(Vec(Bits(32 bits), cp.threadNumPerWarp))
    val divByZero = Payload(Bits(cp.threadNumPerWarp bits))
    val overflow = Payload(Bits(cp.threadNumPerWarp bits))
    val quotientNeg = Payload(Bits(cp.threadNumPerWarp bits))
    val remainderNeg = Payload(Bits(cp.threadNumPerWarp bits))
    val dividend = Seq.fill(mp.stages + 1)(Payload(Vec(UInt(32 bits), cp.threadNumPerWarp)))
    val quotient = Seq.fill(mp.stages + 1)(Payload(Vec(UInt(32 bits), cp.threadNumPerWarp)))
    val remainder = Seq.fill(mp.stages + 1)(Payload(Vec(UInt(33 bits), cp.threadNumPerWarp)))

    val rw = new rwNode.Area {
      this(rwNode.updatePC).setIdle()
    }

    val prepareNode = pipeNodes.head
    val prepare = new prepareNode.Area {
      for (i <- 0 until cp.threadNumPerWarp) {
        val rs1 = this(RS1.value, i)
        val rs2 = this(RS2.value, i)

        val mulA = SInt(64 bits)
        val mulB = SInt(64 bits)
        mulA := rs1.asUInt.resize(64).asSInt
        mulB := rs2.asUInt.resize(64).asSInt
        switch(this(pre.op)) {
          is(OPType.MULH) {
            mulA := rs1.asSInt.resize(64)
            mulB := rs2.asSInt.resize(64)
          }
          is(OPType.MULHSU) {
            mulA := rs1.asSInt.resize(64)
            mulB := rs2.asUInt.resize(64).asSInt
          }
        }

        val product = (mulA * mulB).asBits
        this(mulResult)(i) := Mux(this(pre.op) === OPType.MUL,
          product(31 downto 0),
          product(63 downto 32)
        )

        val signedOp = this(pre.op) === OPType.DIV || this(pre.op) === OPType.REM
        val rs1UInt = rs1.asUInt
        val rs2UInt = rs2.asUInt
        val rs1Negative = rs1.msb
        val rs2Negative = rs2.msb
        val rs1Abs = Mux(signedOp && rs1Negative, U(0, 32 bits) - rs1UInt, rs1UInt)
        val rs2Abs = Mux(signedOp && rs2Negative, U(0, 32 bits) - rs2UInt, rs2UInt)

        this(dividend.head)(i) := rs1Abs
        this(divisor)(i) := rs2Abs
        this(quotient.head)(i) := 0
        this(remainder.head)(i) := 0
        this(originalDividend)(i) := rs1
        this(divByZero)(i) := rs2UInt === 0
        this(overflow)(i) := signedOp && rs1 === B"32'h80000000" && rs2 === B"32'hFFFFFFFF"
        this(quotientNeg)(i) := signedOp && (rs1Negative ^ rs2Negative)
        this(remainderNeg)(i) := signedOp && rs1Negative
      }
    }

    val bitsPerStage = 32 / mp.stages
    for (stageId <- 1 to mp.stages) {
      val computeNode = pipeNodes(stageId)
      val compute = new computeNode.Area {
        def step(
          dividendIn: UInt,
          divisorIn: UInt,
          quotientIn: UInt,
          remainderIn: UInt
        ): (UInt, UInt, UInt) = {
          val shiftedRemainder = (remainderIn(31 downto 0).asBits ## dividendIn(31)).asUInt
          val divisorExt = divisorIn.resize(33)
          val canSubtract = shiftedRemainder >= divisorExt
          val dividendOut = (dividendIn(30 downto 0).asBits ## False).asUInt
          val quotientOut = (quotientIn(30 downto 0).asBits ## canSubtract).asUInt
          val remainderOut = Mux(canSubtract, shiftedRemainder - divisorExt, shiftedRemainder)

          (dividendOut, quotientOut, remainderOut)
        }

        for (i <- 0 until cp.threadNumPerWarp) {
          var dividendNext = this(dividend(stageId - 1))(i)
          var quotientNext = this(quotient(stageId - 1))(i)
          var remainderNext = this(remainder(stageId - 1))(i)

          for (_ <- 0 until bitsPerStage) {
            val next = step(dividendNext, this(divisor)(i), quotientNext, remainderNext)
            dividendNext = next._1
            quotientNext = next._2
            remainderNext = next._3
          }

          this(dividend(stageId))(i) := dividendNext
          this(quotient(stageId))(i) := quotientNext
          this(remainder(stageId))(i) := remainderNext
        }
      }
    }

    val resultNode = pipeNodes.last
    val result = new resultNode.Area {
      this(RD.strb).setAll()

      for (i <- 0 until cp.threadNumPerWarp) {
        switch(this(pre.op)) {
          is(OPType.MUL) {
            this(RD.value, i) := this(mulResult)(i)
          }
          is(OPType.MULH) {
            this(RD.value, i) := this(mulResult)(i)
          }
          is(OPType.MULHSU) {
            this(RD.value, i) := this(mulResult)(i)
          }
          is(OPType.MULHU) {
            this(RD.value, i) := this(mulResult)(i)
          }
          is(OPType.DIV) {
            val signedQuotient = Mux(this(quotientNeg)(i),
              (U(0, 32 bits) - this(quotient.last)(i)).asBits,
              this(quotient.last)(i).asBits
            )
            this(RD.value, i) := Mux(this(divByZero)(i), B"32'hFFFFFFFF",
                                    Mux(this(overflow)(i), B"32'h80000000", signedQuotient))
          }
          is(OPType.DIVU) {
            this(RD.value, i) := Mux(this(divByZero)(i), B"32'hFFFFFFFF", this(quotient.last)(i).asBits)
          }
          is(OPType.REM) {
            val signedRemainder = Mux(this(remainderNeg)(i),
              (U(0, 32 bits) - this(remainder.last)(i)(31 downto 0)).asBits,
              this(remainder.last)(i)(31 downto 0).asBits
            )
            this(RD.value, i) := Mux(this(divByZero)(i), this(originalDividend)(i),
                                    Mux(this(overflow)(i), B"32'h0", signedRemainder))
          }
          is(OPType.REMU) {
            this(RD.value, i) := Mux(this(divByZero)(i),
                                     this(originalDividend)(i),
                                     this(remainder.last)(i)(31 downto 0).asBits)
          }
          default {
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }
  }
}
