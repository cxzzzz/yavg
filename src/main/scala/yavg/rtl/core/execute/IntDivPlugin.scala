package yavg.rtl.core.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import yavg.YavgCoreParam
import yavg.isa.Yavg
import yavg.isa.Yavg.{RD, RS1, RS2}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService

// bitsPerCycle = radixBits * stagesPerCycle; skipChunkBits = 0 disables leading-zero skip.
// parallelLanes controls how many SIMD lanes share the divider datapath in parallel (time-multiplexed across groups).
case class IntDivParam(
    radixBits: Int = 2,
    stagesPerCycle: Int = 1,
    skipChunkBits: Int = 4,
    parallelLanes: Int = 2
) {
  def bitsPerCycle: Int = radixBits * stagesPerCycle
  require(
    radixBits > 0 && stagesPerCycle > 0 && parallelLanes > 0 &&
      (skipChunkBits == 0 || (skipChunkBits > 0 && skipChunkBits % bitsPerCycle == 0)),
    s"Invalid IntDivParam(radixBits=$radixBits, stagesPerCycle=$stagesPerCycle, skipChunkBits=$skipChunkBits, parallelLanes=$parallelLanes)"
  )
  def radix: Int = 1 << radixBits
}

class IntDivPlugin(cp: YavgCoreParam, dp: IntDivParam = IntDivParam())
    extends ExecutePlugin {
  private val lanesPerGroup = dp.parallelLanes min cp.threadNumPerWarp
  require(cp.xlen == 32, "IntDivPlugin currently supports RV32 only")
  require(
    cp.threadNumPerWarp % lanesPerGroup == 0,
    s"IntDiv lanesPerGroup ($lanesPerGroup) must divide threadNumPerWarp (${cp.threadNumPerWarp})"
  )
  require(
    cp.xlen % dp.bitsPerCycle == 0,
    s"IntDiv bitsPerCycle (${dp.bitsPerCycle}) must divide xlen (${cp.xlen})"
  )
  require(
    dp.skipChunkBits == 0 || cp.xlen % dp.skipChunkBits == 0,
    s"IntDiv skipChunkBits (${dp.skipChunkBits}) must divide xlen (${cp.xlen})"
  )

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq.empty

  object OPType extends SpinalEnum {
    val DIV, DIVU, REM, REMU = newElement()
  }

  val pre = during setup new Area {
    val op = Payload(OPType())

    decodeDefault(ScheduleService.earlyResume -> True)
    add(Yavg.DIV()).decode(op -> OPType.DIV)
    add(Yavg.DIVU()).decode(op -> OPType.DIVU)
    add(Yavg.REM()).decode(op -> OPType.REM)
    add(Yavg.REMU()).decode(op -> OPType.REMU)

    val wbNode = host[RegfileService].addWriteBackNode(RD, 0)
    setup()
  }

  val logic = during build new Area {
    val inNode, absNode, skipNode = Node()
    val splitCtrl, divCtrl, postCtrl = CtrlLink()
    val wbNode = pre.wbNode

    inNode >> DecoupleL() >> splitCtrl >-> absNode >-> skipNode >-> divCtrl >-> postCtrl >> wbNode

    private val groupCount = cp.threadNumPerWarp / lanesPerGroup
    private val groupIdxWidth = log2Up(groupCount)
    private val multWidth = 32 + dp.radixBits
    private val oddIndices = (3 until dp.radix by 2).toSeq
    private val maxIters = cp.xlen / dp.bitsPerCycle
    private val iterWidth = log2Up(maxIters + 1)

    val groupIdx = Payload(UInt(groupIdxWidth bits))
    val groupMask = Payload(Bits(lanesPerGroup bits))
    val isLastGroup = Payload(Bool())
    val grpRs1 = Payload(Vec.fill(lanesPerGroup)(Bits(32 bits)))
    val grpRs2 = Payload(Vec.fill(lanesPerGroup)(Bits(32 bits)))

    val absDividend = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))
    val absDivisor = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))
    val oddMults =
      if (oddIndices.nonEmpty)
        Some(Payload(Vec.fill(lanesPerGroup)(Vec.fill(oddIndices.size)(UInt(multWidth bits)))))
      else None
    val initDividend = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))
    val initRemainder = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))
    val divByZero = Payload(Vec.fill(lanesPerGroup)(Bool()))
    val overflow = Payload(Vec.fill(lanesPerGroup)(Bool()))
    val quotientNeg = Payload(Vec.fill(lanesPerGroup)(Bool()))
    val remainderNeg = Payload(Vec.fill(lanesPerGroup)(Bool()))
    val initIters = Payload(UInt(iterWidth bits))

    val finalQuotient = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))
    val finalRemainder = Payload(Vec.fill(lanesPerGroup)(UInt(32 bits)))

    def reconstructMults(
        d1: UInt,
        odds: Option[Vec[UInt]]
    ): Map[Int, UInt] = {
      val oddMap = scala.collection.mutable.Map[Int, UInt](
        1 -> d1.resize(multWidth)
      )
      odds.foreach { vec =>
        for ((m, idx) <- oddIndices.zipWithIndex) {
          oddMap(m) = vec(idx)
        }
      }
      (1 until dp.radix).map { k =>
        val shift = Integer.numberOfTrailingZeros(k)
        val odd = k >> shift
        k -> (oddMap(odd) << shift).resize(multWidth)
      }.toMap
    }

    def radixStep(
        dividendIn: UInt,
        mults: Map[Int, UInt],
        quotientIn: UInt,
        remainderIn: UInt
    ): (UInt, UInt, UInt) = {
      val shiftedRem =
        (remainderIn.asBits ## dividendIn(31 downto (32 - dp.radixBits))).asUInt
      val diffWidth = multWidth + 1
      val diffs = (1 until dp.radix).map { k =>
        shiftedRem.resize(diffWidth) - mults(k).resize(diffWidth)
      }

      // `!diffs.msb` is monotonic in k, so each right subtree's leftmost validity
      // directly selects between the left and right halves without waiting on qDigit.
      val entries =
        (True, U(0, dp.radixBits bits), shiftedRem(31 downto 0)) +:
          diffs.zipWithIndex.map { case (d, idx) =>
            (!d.msb, U(idx + 1, dp.radixBits bits), d(31 downto 0))
          }
      val (_, qDigit, remOut) = entries.reduceBalancedTree { (lo, hi) =>
        (lo._1, Mux(hi._1, hi._2, lo._2), Mux(hi._1, hi._3, lo._3))
      }

      val dividendOut =
        (dividendIn(31 - dp.radixBits downto 0).asBits ## B(0, dp.radixBits bits)).asUInt
      val quotientOut =
        (quotientIn(31 - dp.radixBits downto 0).asBits ## qDigit.asBits).asUInt

      (dividendOut, quotientOut, remOut)
    }

    // Splits a warp's SIMD lanes into active groups of `lanesPerGroup`, skipping all-inactive groups.
    val splitStage = new splitCtrl.Area {
      val remainingGroups = Reg(Bits(groupCount bits)) init 0
      val rawGroupActive = Vec.tabulate(groupCount) { g =>
        this(cp.threadMask)(g * lanesPerGroup, lanesPerGroup bits).orR
      }.asBits
      val activeGroups = Mux(remainingGroups === 0, rawGroupActive, remainingGroups)
      val chosenOh = OHMasking.first(activeGroups)
      val chosenIdx = OHToUInt(chosenOh)
      val nextRemaining = activeGroups & ~chosenOh
      val last = !nextRemaining.orR

      duplicateWhen(!last)

      this(groupIdx) := chosenIdx
      this(isLastGroup) := last

      val groupMasks = Vec.tabulate(groupCount) { g =>
        this(cp.threadMask)(g * lanesPerGroup, lanesPerGroup bits)
      }
      this(groupMask) := groupMasks(chosenIdx)

      for (l <- 0 until lanesPerGroup) {
        val rs1Choices = Vec.tabulate(groupCount)(g => this(RS1.value, g * lanesPerGroup + l))
        val rs2Choices = Vec.tabulate(groupCount)(g => this(RS2.value, g * lanesPerGroup + l))
        this(grpRs1)(l) := rs1Choices(chosenIdx)
        this(grpRs2)(l) := rs2Choices(chosenIdx)
      }

      when(down.isFiring) {
        remainingGroups := nextRemaining
      }
    }

    val absStage = new absNode.Area {
      val op = this(pre.op)
      val signedOp = op === OPType.DIV || op === OPType.REM

      for (l <- 0 until lanesPerGroup) {
        val rs1 = this(grpRs1)(l)
        val rs2 = this(grpRs2)(l)
        val rs1U = rs1.asUInt
        val rs2U = rs2.asUInt
        val rs1Neg = rs1.msb
        val rs2Neg = rs2.msb

        val dz = rs2 === 0
        val ovf = signedOp && rs1 === B"32'h80000000" && rs2 === B"32'hFFFFFFFF"
        val absD1 = Mux(signedOp && rs1Neg, U(0, 32 bits) - rs1U, rs1U)
        val absD2 = Mux(signedOp && rs2Neg, U(0, 32 bits) - rs2U, rs2U)

        this(absDividend)(l) := absD1
        this(absDivisor)(l) := absD2
        // Preserve raw rs1 in initRemainder for divByZero lanes so REM/REMU
        // can return rs1 without carrying wide RS1 across pipeline stages.
        this(initRemainder)(l) := rs1U.andMask(dz)
        this(divByZero)(l) := dz
        this(overflow)(l) := ovf
        this(quotientNeg)(l) := signedOp && (rs1Neg ^ rs2Neg)
        this(remainderNeg)(l) := signedOp && rs1Neg

        oddMults.foreach { oddPayload =>
          val multMap = scala.collection.mutable.Map[Int, UInt](
            1 -> absD2.resize(multWidth)
          )
          for (k <- 2 until dp.radix) {
            multMap(k) =
              if (k % 2 == 0) (multMap(k / 2) << 1).resize(multWidth)
              else multMap(k - 1) + multMap(1)
          }
          for ((m, idx) <- oddIndices.zipWithIndex) {
            this(oddPayload)(l)(idx) := multMap(m)
          }
        }
      }
    }

    val skipStage = new skipNode.Area {
      if (dp.skipChunkBits == 0) {
        for (l <- 0 until lanesPerGroup) {
          this(initDividend)(l) := this(absDividend)(l)
        }
        this(initIters) := U(maxIters, iterWidth bits)
      } else {
        val numChunks = 32 / dp.skipChunkBits
        val itersPerChunk = dp.skipChunkBits / dp.bitsPerCycle
        val chunkNonZero = Vec.tabulate(numChunks) { c =>
          (0 until lanesPerGroup)
            .map { l =>
              this(groupMask)(l) && !this(divByZero)(l) &&
                this(absDividend)(l)(c * dp.skipChunkBits, dp.skipChunkBits bits).orR
            }
            .reduce(_ || _)
        }
        val topChunkOh = OHMasking.last(chunkNonZero)

        this(initIters) := MuxOH.or(
          topChunkOh,
          (0 until numChunks).map(c => U((c + 1) * itersPerChunk, iterWidth bits)),
          bypassIfSingle = false
        )
        for (l <- 0 until lanesPerGroup) {
          this(initDividend)(l) := MuxOH.or(
            topChunkOh,
            (0 until numChunks).map { c =>
              val skipBits = (numChunks - 1 - c) * dp.skipChunkBits
              (this(absDividend)(l) << skipBits).resize(32)
            },
            bypassIfSingle = false
          )
        }
      }
    }

    val computeStage = new divCtrl.Area {
      val running = RegInit(False)
      val remIters = Reg(UInt(iterWidth bits)) init 0
      val workDividend = Vec.fill(lanesPerGroup)(Reg(UInt(32 bits)))
      val workQuotient = Vec.fill(lanesPerGroup)(Reg(UInt(32 bits)) init 0)
      val workRemainder = Vec.fill(lanesPerGroup)(Reg(UInt(32 bits)) init 0)

      val curIters = Mux(running, remIters, this(initIters))
      val zeroIter = curIters === 0
      val lastIter = curIters <= 1

      for (l <- 0 until lanesPerGroup) {
        val curDiv = Mux(running, workDividend(l), this(initDividend)(l))
        // workQuotient/workRemainder are cleared on reset and down.isFiring, avoiding running-gated muxes before subtractors.
        val curQuot = workQuotient(l)
        val curRem = workRemainder(l)
        val mults = reconstructMults(
          this(absDivisor)(l),
          oddMults.map(p => this(p)(l))
        )

        var d = curDiv
        var q = curQuot
        var r = curRem
        for (_ <- 0 until dp.stagesPerCycle) {
          val (dNext, qNext, rNext) = radixStep(d, mults, q, r)
          d = dNext
          q = qNext
          r = rNext
        }

        val dz = this(divByZero)(l)
        // `zeroIter` only occurs when `!running`, where `initRemainder` already
        // holds `0` for normal lanes and raw `rs1` for `divByZero` lanes.
        this(finalQuotient)(l) := q.andMask(!zeroIter)
        this(finalRemainder)(l) := Mux(zeroIter || dz, this(initRemainder)(l), r)

        when(isValid && !lastIter) {
          workDividend(l) := d
          workQuotient(l) := q
          workRemainder(l) := r
        }
      }

      when(isValid) {
        when(!lastIter) {
          haltIt()
          running := True
          remIters := curIters - 1
        } otherwise {
          when(down.isFiring) {
            running := False
            workQuotient.foreach(_ := 0)
            workRemainder.foreach(_ := 0)
          }
        }
      }
    }

    val postStage = new postCtrl.Area {
      val op = this(pre.op)
      val last = this(isLastGroup)
      val gIdx = this(groupIdx)

      val resultBuf = Vec.fill(cp.threadNumPerWarp)(Reg(Bits(32 bits)))
      val groupResult = Vec.fill(lanesPerGroup)(Bits(32 bits))

      for (l <- 0 until lanesPerGroup) {
        val dz = this(divByZero)(l)
        val ovf = this(overflow)(l)
        val qNeg = this(quotientNeg)(l)
        val rNeg = this(remainderNeg)(l)
        val qAbs = this(finalQuotient)(l)
        val rAbs = this(finalRemainder)(l)

        switch(op) {
          is(OPType.DIV) {
            val signedQ = Mux(qNeg, (U(0, 32 bits) - qAbs).asBits, qAbs.asBits)
            groupResult(l) := Mux(
              dz,
              B"32'hFFFFFFFF",
              Mux(ovf, B"32'h80000000", signedQ)
            )
          }
          is(OPType.DIVU) {
            groupResult(l) := Mux(dz, B"32'hFFFFFFFF", qAbs.asBits)
          }
          is(OPType.REM) {
            val signedR = Mux(rNeg, (U(0, 32 bits) - rAbs).asBits, rAbs.asBits)
            groupResult(l) := Mux(
              dz,
              rAbs.asBits,
              Mux(ovf, B"32'h0", signedR)
            )
          }
          is(OPType.REMU) {
            groupResult(l) := rAbs.asBits
          }
        }
      }

      terminateWhen(!last)
      ignoreReadyWhen(!last)

      when(isValid && !last) {
        for (g <- 0 until groupCount; l <- 0 until lanesPerGroup) {
          when(gIdx === g) {
            resultBuf(g * lanesPerGroup + l) := groupResult(l)
          }
        }
      }

      this(RD.strb).setAll()
      for (g <- 0 until groupCount; l <- 0 until lanesPerGroup) {
        val lane = g * lanesPerGroup + l
        this(RD.value, lane) := Mux(gIdx === g, groupResult(l), resultBuf(lane))
      }
    }
  }
}
