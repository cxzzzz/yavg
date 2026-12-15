package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService

/** Fully pipelined 3-stage RV32M integer multiplier (II = 1 warp/cycle).
  *
  * Extends 32-bit operands to 33-bit signed values and splits `mulA` into two
  * 17-bit signed halves (`aLo` [0, 65535], `aHi` [-65536, 65535]) multiplied by
  * 33-bit signed `mulB`, allowing each lane to map onto two 27x36 DSP blocks
  * with registered inputs and outputs.
  */
class IntMulPlugin(cp: YavgCoreParam) extends ExecutePlugin {
  require(cp.xlen == 32, "IntMulPlugin currently supports RV32 only")

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq.empty

  object OPType extends SpinalEnum {
    val MUL, MULH, MULHSU, MULHU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(ScheduleService.earlyResume -> True)
    add(Yavg.MUL()).decode(op -> OPType.MUL)
    add(Yavg.MULH()).decode(op -> OPType.MULH)
    add(Yavg.MULHSU()).decode(op -> OPType.MULHSU)
    add(Yavg.MULHU()).decode(op -> OPType.MULHU)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area {
    val inNode, mulNode, sumNode, outNode = new Node()
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >-> mulNode >-> sumNode >-> outNode
    outNode >> ForkL(synchronous = false) >> Seq(wbNode, rwNode)

    val aLo = Payload(Vec(SInt(17 bits), cp.threadNumPerWarp))
    val aHi = Payload(Vec(SInt(17 bits), cp.threadNumPerWarp))
    val bExt = Payload(Vec(SInt(33 bits), cp.threadNumPerWarp))
    val pLo = Payload(Vec(SInt(50 bits), cp.threadNumPerWarp))
    val pHi = Payload(Vec(SInt(50 bits), cp.threadNumPerWarp))

    val rw = new rwNode.Area {
      this(rwNode.updatePC).setIdle()
    }

    // Stage 0 -> 1: sign/zero-extend to 33-bit signed and split operand A (registered into DSP inputs)
    val prepare = new inNode.Area {
      val op = this(pre.op)
      val rs1Signed = op === OPType.MULH || op === OPType.MULHSU
      val rs2Signed = op === OPType.MULH

      for (i <- 0 until cp.threadNumPerWarp) {
        val rs1 = this(RS1.value, i)
        val rs2 = this(RS2.value, i)
        val aSign = rs1Signed && rs1.msb
        val bSign = rs2Signed && rs2.msb

        this(aLo)(i) := (False ## rs1(15 downto 0)).asSInt
        this(aHi)(i) := (aSign ## rs1(31 downto 16)).asSInt
        this(bExt)(i) := (bSign ## rs2).asSInt
      }
    }

    // Stage 1 -> 2: partial products (17x33 -> 50-bit signed, registered at DSP outputs)
    val multiply = new mulNode.Area {
      for (i <- 0 until cp.threadNumPerWarp) {
        this(pLo)(i) := this(aLo)(i) * this(bExt)(i)
        this(pHi)(i) := this(aHi)(i) * this(bExt)(i)
      }
    }

    // Stage 2 -> 3: recombine partial products and select low/high 32-bit result
    val combine = new sumNode.Area {
      this(RD.strb).setAll()
      val isLow = this(pre.op) === OPType.MUL

      for (i <- 0 until cp.threadNumPerWarp) {
        val fullProduct = (this(pLo)(i).resize(66) + (this(pHi)(i) << 16)).asBits
        this(RD.value, i) := Mux(
          isLow,
          fullProduct(31 downto 0),
          fullProduct(63 downto 32)
        )
      }
    }
  }
}
