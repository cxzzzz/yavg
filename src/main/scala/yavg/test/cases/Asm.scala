package yavg.test.cases

import yavg.YavgCoreParam
import yavg.isa.Instruction
import yavg.isa.Yavg._

import scala.collection.mutable
import scala.language.implicitConversions

/** Element inside a flat `Program.asm(...)` / `asmAt(...)` block. */
sealed trait AsmItem

/** Symbolic address label (0 bytes, resolved in Pass 1). */
case class Label(name: String) extends AsmItem

/** Origin directive starting a new code segment at `addr` (shares label table). */
case class AT(addr: Long) extends AsmItem

private[cases] case class RawInstr(instr: Instruction) extends AsmItem
private[cases] case class ItemGroup(items: Seq[AsmItem]) extends AsmItem
private[cases] case class FixupItem(
  sizeBytes: Int,
  resolve: (Long, Label => Long) => Seq[Instruction]
) extends AsmItem

/** Lightweight two-pass assembler helpers built directly on `yavg.isa.Yavg` instructions. */
object Asm {
  implicit def instrToAsm(instr: Instruction): AsmItem = RawInstr(instr)
  implicit def instrSeqToAsm(instrs: Seq[Instruction]): AsmItem =
    ItemGroup(instrs.map(RawInstr))
  implicit def itemSeqToAsm(items: Seq[AsmItem]): AsmItem = ItemGroup(items)

  /** Branch to a symbolic `Label` (auto-computes halfword offset `(target - pc) / 2`). */
  implicit class BranchTargetExt(val instr: BType) extends AnyVal {
    def TO(target: Label): AsmItem = FixupItem(4, (pc, addrOf) => {
      val delta = addrOf(target) - pc
      require(delta % 4 == 0, s"Unaligned branch offset $delta for label '${target.name}'")
      val halfOffset = delta / 2
      require(
        halfOffset >= -2048 && halfOffset <= 2047,
        s"Branch offset $delta out of 12-bit signed range for label '${target.name}'"
      )
      Seq(instr.IMM(halfOffset))
    })
  }

  /** Unconditional jump to a symbolic `Label` (auto-computes halfword offset `(target - pc) / 2`). */
  implicit class JalTargetExt(val instr: JAL) extends AnyVal {
    def TO(target: Label): AsmItem = FixupItem(4, (pc, addrOf) => {
      val delta = addrOf(target) - pc
      require(delta % 4 == 0, s"Unaligned JAL offset $delta for label '${target.name}'")
      val halfOffset = delta / 2
      require(
        halfOffset >= -(1 << 19) && halfOffset < (1 << 19),
        s"JAL offset $delta out of 20-bit signed range for label '${target.name}'"
      )
      Seq(instr.IMM(halfOffset))
    })
  }

  /** Exit current warp (`tmc x0`). */
  def EXIT(): Instruction = TMC().RS1(0)

  /** Load a 32-bit immediate into `rd` (1 `ADDI` if in [-2048, 2047], otherwise `LUI + ADDI`). */
  def LI(rd: Int, value: Long): AsmItem = {
    val signed32 = value.toInt
    if (signed32 >= -2048 && signed32 <= 2047) {
      RawInstr(ADDI().RS1(0).RD(rd).IMM(signed32))
    } else {
      ItemGroup(encodeLuiAddi(rd, value).map(RawInstr))
    }
  }

  /** Load the resolved 32-bit address of `target` into `rd` (fixed 8 bytes: `LUI + ADDI`). */
  def LA(rd: Int, target: Label): AsmItem = FixupItem(8, (_, addrOf) =>
    encodeLuiAddi(rd, addrOf(target))
  )

  def fullThreadMask(cp: YavgCoreParam): Int =
    (1 << cp.threadNumPerWarp) - 1

  def bigIntToBytes(value: BigInt, width: Int = 32): Array[Byte] = {
    val bytes = new Array[Byte](width / 8)
    var v = value
    for (i <- bytes.indices) {
      bytes(i) = (v & 0xff).toByte
      v = v >> 8
    }
    bytes
  }

  private def encodeLuiAddi(rd: Int, value: Long): Seq[Instruction] = {
    val u32 = value & 0xffffffffL
    val low12 = (u32 & 0xfffL).toInt
    val high20 = ((u32 >> 12) & 0xfffffL).toInt
    val (luiImm, addiImm) = if ((low12 & 0x800) != 0) {
      ((high20 + 1) & 0xfffff, low12 - 4096)
    } else {
      (high20, low12)
    }
    Seq(
      LUI().RD(rd).IMM(luiImm),
      ADDI().RS1(rd).RD(rd).IMM(addiImm)
    )
  }

  private def flatten(items: Seq[AsmItem]): Seq[AsmItem] =
    items.flatMap {
      case ItemGroup(inner) => flatten(inner)
      case other            => Seq(other)
    }

  /** Two-pass assembler turning flat `AsmItem`s into address-mapped code segments. */
  def assemble(baseAddr: Long, items: Seq[AsmItem]): Map[Long, Seq[Instruction]] = {
    val flat = flatten(items)
    val labels = mutable.Map[Label, Long]()

    // Pass 1: assign addresses to labels and split into segments by AT(...)
    val segments = mutable.ArrayBuffer[(Long, mutable.ArrayBuffer[(Long, AsmItem)])]()
    var curSegBase = baseAddr
    var curSegItems = mutable.ArrayBuffer[(Long, AsmItem)]()
    var pc = baseAddr

    def flushSegment(): Unit = {
      if (curSegItems.nonEmpty) {
        segments += (curSegBase -> curSegItems)
        curSegItems = mutable.ArrayBuffer[(Long, AsmItem)]()
      }
    }

    flat.foreach {
      case l: Label =>
        require(!labels.contains(l), s"Duplicate label '${l.name}'")
        labels(l) = pc
      case AT(newAddr) =>
        flushSegment()
        curSegBase = newAddr
        pc = newAddr
      case r: RawInstr =>
        require(r.instr.width == 32, s"Unsupported instruction width: ${r.instr.width}")
        curSegItems += (pc -> r)
        pc += 4
      case f: FixupItem =>
        curSegItems += (pc -> f)
        pc += f.sizeBytes
      case ItemGroup(_) =>
        throw new IllegalStateException("Unflattened ItemGroup")
    }
    flushSegment()

    val addrOf: Label => Long = l =>
      labels.getOrElse(l, throw new IllegalArgumentException(s"Undefined label '${l.name}'"))

    // Pass 2: emit instructions and resolve all label fixups
    segments.map { case (segAddr, segItems) =>
      val instrs = segItems.flatMap {
        case (_, RawInstr(instr)) => Seq(instr)
        case (itemPc, FixupItem(sizeBytes, resolve)) =>
          val emitted = resolve(itemPc, addrOf)
          require(
            emitted.length * 4 == sizeBytes,
            s"FixupItem size mismatch at 0x${itemPc.toHexString}: expected ${sizeBytes / 4} instrs, got ${emitted.length}"
          )
          emitted
        case _ => Seq.empty
      }.toSeq
      segAddr -> instrs
    }.toMap
  }
}
