package yavg.test.cases

import yavg.isa.Instruction

/** Test program containing code/data segments and entry PC. */
case class Program(
  code: Map[Long, Seq[Instruction]] = Map.empty,
  data: Map[Long, Array[Byte]] = Map.empty,
  startupPC: Long = 0L
) {
  /** Add code segment at `addr`. */
  def codeAt(addr: Long)(instrs: Instruction*): Program =
    copy(code = code + (addr -> instrs.toSeq))

  /** Assemble `AsmItem`s (instructions, labels, pseudo-ops) into code segment(s) starting at `addr`. */
  def asmAt(addr: Long)(items: AsmItem*): Program = {
    val segments = Asm.assemble(addr, items)
    copy(code = code ++ segments)
  }

  /** Add data segment at `addr`. */
  def dataAt(addr: Long, bytes: Array[Byte]): Program =
    copy(data = data + (addr -> bytes))

  /** Set startup PC. */
  def startAt(pc: Long): Program = copy(startupPC = pc)

  /** All instructions across all code segments. */
  def allInstrs: Seq[Instruction] = code.values.flatten.toSeq

  /** Whether every instruction in this program is supported by the target ISA. */
  def canRun(supported: Seq[Instruction]): Boolean =
    allInstrs.forall(instr => supported.exists(_.getClass == instr.getClass))
}

object Program {
  def empty: Program = Program()

  /** Assemble `AsmItem`s starting at address 0. */
  def asm(items: AsmItem*): Program = empty.asmAt(0L)(items: _*)

  /** Load program image from a raw binary file. */
  def fromBinary(path: String, loadAddr: Long = 0L): Program = {
    val bin = new java.io.FileInputStream(path)
    try {
      val binData = new Array[Byte](bin.available())
      bin.read(binData)
      Program.empty.dataAt(loadAddr, binData).startAt(loadAddr)
    } finally {
      bin.close()
    }
  }
}

/** Test case metadata, program image, and hardware cycle budget. */
case class TestCase(
  name: String,
  description: String,
  program: Program,
  tags: Set[String] = Set.empty,
  maxCycles: Long = 2_000_000L
)
