package yavg.rtl.lib.cache

import spinal.core._
import spinal.lib._

import yavg.rtl.lib.FlowSink

private[cache] case class CacheDataWrite(layout: CacheLayout, withMask: Boolean = false) extends Bundle {
  val way = UInt(layout.wayWidth bits)
  val set = UInt(layout.setWidth bits)
  val beat = UInt(layout.beatWidth bits)
  val data = Bits(layout.beatBits bits)
  val mask = withMask generate Bits(layout.beatBytes bits)
}

private[cache] case class CacheTagWrite(layout: CacheLayout) extends Bundle {
  val way = UInt(layout.wayWidth bits)
  val set = UInt(layout.setWidth bits)
  val tag = UInt(layout.tagWidth bits)
}

private[cache] case class CacheWaySet(layout: CacheLayout) extends Bundle {
  val way = UInt(layout.wayWidth bits)
  val set = UInt(layout.setWidth bits)
}

/** Shared tag/data/valid/replacement storage for `ReadOnlyCache` and `ReadWriteCache`. */
private[cache] class CacheArrays(layout: CacheLayout, withMask: Boolean) extends Area {
  val invalidate = Bool()

  val writeData = FlowSink(CacheDataWrite(layout, withMask))
  private val dataMems = Seq.fill(layout.ways)(Mem(Bits(layout.beatBits bits), layout.sets * layout.burstLen))

  writeData.onFire { w =>
    val writeAddr = w.set @@ w.beat
    for (way <- 0 until layout.ways) {
      when(w.way === way) {
        if (withMask) dataMems(way).write(writeAddr, w.data, mask = w.mask)
        else dataMems(way).write(writeAddr, w.data)
      }
    }
  }

  val writeTag = Flow(CacheTagWrite(layout))
  val invalidateWay = Flow(CacheWaySet(layout))
  private val validBits = Vec.fill(layout.ways)(Reg(Bits(layout.sets bits)) init 0)
  private val tagMems = Seq.fill(layout.ways)(Mem(UInt(layout.tagWidth bits), layout.sets))

  val recordHit = FlowSink(CacheWaySet(layout))
  private val repl = layout.replacement.build(layout.sets, layout.ways)

  when(writeTag.fire) {
    val w = writeTag.payload
    for (way <- 0 until layout.ways) {
      when(w.way === way) {
        tagMems(way).write(w.set, w.tag)
        validBits(way)(w.set) := True
      }
    }
    repl.recordFill(w.set, w.way)
  }

  when(invalidateWay.fire) {
    validBits(invalidateWay.way)(invalidateWay.set) := False
  }

  // Stage recordHit by 1 cycle to cut tagMems -> PLRU state array paths without per-policy forwarding.
  val recordHitPiped = recordHit.flow.stage()
  when(recordHitPiped.fire) {
    repl.recordHit(recordHitPiped.set, recordHitPiped.way)
  }

  private def readValids(set: UInt): Bits =
    Vec.tabulate(layout.ways)(w => validBits(w)(set)).asBits

  // Masks same-cycle global invalidate and victimWay invalidation for lookupStage.
  def lookupValids(set: UInt): Bits = {
    val invMask = UIntToOh(invalidateWay.way, layout.ways)
      .andMask(invalidateWay.fire && invalidateWay.set === set)
    readValids(set).andMask(!invalidate) & ~invMask
  }

  def readSync(set: UInt, beat: UInt, enable: Bool, readData: Bool = True): (Vec[UInt], Vec[Bits]) = {
    val readAddr = set @@ beat
    val tags = Vec.tabulate(layout.ways)(w => tagMems(w).readSync(set, enable = enable))
    val data = Vec.tabulate(layout.ways)(w => dataMems(w).readSync(readAddr, enable = enable && readData))
    (tags, data)
  }

  def selectVictim(set: UInt, reservedWays: Bits): UInt = {
    val availWays = ~reservedWays
    val invalidAvail = ~readValids(set) & availWays
    val replVictim = repl.selectVictim(set)
    Mux(
      invalidAvail.orR,
      OHToUInt(OHMasking.first(invalidAvail)),
      Mux(availWays(replVictim), replVictim, OHToUInt(OHMasking.first(availWays)))
    )
  }

  // Placed last in this Area so same-cycle invalidate overrides writeTag, invalidateWay, and recordHit.
  when(invalidate) {
    validBits.foreach(_ := 0)
    repl.clear()
  }
}
