package yavg.test.runner

import scribe.AnyLogging
import spinal.core.IntToBuilder
import spinal.core.sim._
import yavg.rtl.board.tangconsole.TangConsoleYavgTop
import yavg.rtl.core.YavgCore
import yavg.test.cases.Program

import scala.language.postfixOps

/** Simulation target for TangConsoleYavgTop driven through its UART loader protocol. */
object TangConsoleTarget extends AnyLogging with SimTarget[TangConsoleYavgTop] {
  override def coresOf(dut: TangConsoleYavgTop): Seq[YavgCore] = dut.soc.socket.cores
  override def clockPeriod: Long = timeToLong(83 ns)

  override def open(dut: TangConsoleYavgTop): TargetHandle = new TargetHandle {
    private val cd = dut.clockDomain
    private val loader = new UartSimDriver(
      dut.io.rxp,
      dut.io.txp,
      cd,
      baudCyclesOverride = Some(7 * 8),
      baudPeriodOverride = Some(4_648_000L)
    )

    private def le32(value: BigInt): Seq[Int] =
      (0 until 4).map(i => ((value >> (8 * i)) & 0xff).toInt)

    private def checkResponse(rsp: Seq[Int], status: Int, data: BigInt = 0): Unit = {
      assert(rsp.head == 0x79, s"Bad loader response magic: ${rsp.map(b => f"$b%02x").mkString(" ")}")
      assert(rsp(1) == status, s"Bad loader status: expected 0x$status%02x got 0x${rsp(1)}%02x")
      val rspData = rsp.drop(2).zipWithIndex.foldLeft(BigInt(0)) { case (acc, (byte, i)) =>
        acc | (BigInt(byte) << (8 * i))
      }
      assert(rspData == data, s"Bad loader data: expected 0x${data.toString(16)} got 0x${rspData.toString(16)}")
    }

    private def exchange(bytes: Seq[Int]): Seq[Int] = {
      var rsp = Seq.empty[Int]
      val receiver = fork {
        rsp = loader.recvBytes(6)
      }
      loader.sendBytes(bytes)
      receiver.join()
      rsp
    }

    private def syncLoader(): Unit = {
      val rsp = exchange(Seq.fill(8)(0x55))
      checkResponse(rsp, 0x55, BigInt("55555555", 16))
    }

    private def write32(addr: BigInt, data: BigInt): Unit = {
      val rsp = exchange(Seq(0x59, 0x01) ++ le32(addr) ++ le32(data))
      checkResponse(rsp, 0x00)
    }

    private def read32(addr: BigInt): BigInt = {
      val rsp = exchange(Seq(0x59, 0x02) ++ le32(addr))
      assert(rsp.head == 0x79, s"Bad read response magic: ${rsp.map(b => f"$b%02x").mkString(" ")}")
      assert(rsp(1) == 0x00, f"Bad read status: 0x${rsp(1)}%02x")
      rsp.drop(2).zipWithIndex.foldLeft(BigInt(0)) { case (acc, (byte, i)) =>
        acc | (BigInt(byte) << (8 * i))
      }
    }

    private def writeBytes(addr: Long, bytes: Array[Byte]): Option[(BigInt, BigInt)] = {
      var first: Option[(BigInt, BigInt)] = None
      var i = 0
      while (i < bytes.length) {
        val word = (0 until 4).foldLeft(BigInt(0)) { case (acc, offset) =>
          val value = if (i + offset < bytes.length) bytes(i + offset) & 0xff else 0
          acc | (BigInt(value) << (8 * offset))
        }
        val curAddr = BigInt(addr + i)
        write32(curAddr, word)
        if (first.isEmpty) first = Some((curAddr, word))
        i += 4
      }
      first
    }

    override def reset(): Unit = {
      dut.io.rxp #= true
      cd.forkStimulus(83 ns)
      syncLoader()
    }

    override def load(program: Program): Unit = {
      logger.info("load init data using UART loader")
      val dataChecks = program.data.flatMap { case (addr, data) => writeBytes(addr, data) }

      logger.info("load instructions using UART loader")
      val codeChecks = program.code.flatMap { case (addr, instrs) =>
        instrs.zipWithIndex.map { case (instr, i) =>
          assert(instr.width == 32)
          val curAddr = BigInt(addr + i * 4)
          val word = instr.encode() & 0xffffffffL
          write32(curAddr, word)
          (curAddr, word)
        }.headOption
      }

      (dataChecks.headOption ++ codeChecks.headOption).foreach { case (addr, expected) =>
        val actual = read32(addr)
        assert(
          actual == expected,
          s"Loader readback mismatch at 0x${addr.toString(16)}: expected 0x${expected.toString(16)} got 0x${actual.toString(16)}"
        )
      }
    }

    override def start(startupPC: Long): Unit = {
      logger.info("start kernel using UART loader")
      val rsp = exchange(Seq(0x59, 0x03) ++ le32(startupPC) ++ le32(0))
      checkResponse(rsp, 0x00)
    }
  }
}
