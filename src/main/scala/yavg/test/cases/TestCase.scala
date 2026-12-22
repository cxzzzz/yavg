package yavg.test.cases

import java.io.File
import java.nio.file.{Files, Paths}

import yavg.isa.Instruction

case class Program(
    code: Map[Long, Seq[Instruction]] = Map.empty,
    data: Map[Long, Array[Byte]] = Map.empty,
    startupPC: Long = 0L
) {
  def codeAt(addr: Long)(instrs: Instruction*): Program =
    copy(code = code + (addr -> instrs.toSeq))

  def asmAt(addr: Long)(items: AsmItem*): Program = {
    val segments = Asm.assemble(addr, items)
    copy(code = code ++ segments)
  }

  def dataAt(addr: Long, bytes: Array[Byte]): Program =
    copy(data = data + (addr -> bytes))

  def startAt(pc: Long): Program = copy(startupPC = pc)

  def allInstrs: Seq[Instruction] = code.values.flatten.toSeq

  def canRun(supported: Seq[Instruction]): Boolean =
    allInstrs.forall(instr => supported.exists(_.getClass == instr.getClass))

  /** Flattens `data` and 4-byte little-endian encoded `code` into `(address, bytes)` segments. */
  def byteSegments: Seq[(Long, Array[Byte])] = {
    val codeSegs = code.toSeq.collect {
      case (addr, instrs) if instrs.nonEmpty =>
        assert((addr & 3L) == 0, s"Unaligned instruction address: 0x${addr.toHexString}")
        val bytes = new Array[Byte](instrs.length * 4)
        instrs.zipWithIndex.foreach { case (instr, idx) =>
          assert(instr.width == 32, s"Expected 32-bit instruction width, got ${instr.width}")
          val word = (instr.encode() & 0xffffffffL).toInt
          val base = idx * 4
          bytes(base + 0) = (word & 0xff).toByte
          bytes(base + 1) = ((word >>> 8) & 0xff).toByte
          bytes(base + 2) = ((word >>> 16) & 0xff).toByte
          bytes(base + 3) = ((word >>> 24) & 0xff).toByte
        }
        addr -> bytes
    }
    data.toSeq ++ codeSegs
  }
}

object Program {
  def empty: Program = Program()

  def asm(items: AsmItem*): Program = empty.asmAt(0L)(items: _*)

  def fromBinary(path: String, loadAddr: Long = 0L): Program = {
    val binData = Files.readAllBytes(Paths.get(path))
    Program.empty.dataAt(loadAddr, binData).startAt(loadAddr)
  }
}

class TestCase private (
    val name: String,
    val description: String,
    private val staticProgram: Option[Program],
    val programFor: File => Program,
    val maxCycles: Long
) {
  def program: Program = staticProgram.getOrElse(
    throw new UnsupportedOperationException(
      s"TestCase '$name' is workspace-built; resolve it via programFor(workDir)"
    )
  )
}

object TestCase {
  def apply(
      name: String,
      description: String,
      program: Program,
      maxCycles: Long = 2_000_000L
  ): TestCase =
    new TestCase(name, description, Some(program), _ => program, maxCycles)

  def fromWorkspace(
      name: String,
      description: String,
      maxCycles: Long = 2_000_000L
  )(programFor: File => Program): TestCase =
    new TestCase(name, description, None, programFor, maxCycles)
}
