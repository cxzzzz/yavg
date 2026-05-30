package yavg.test.runner

import spinal.core.IntToBuilder
import spinal.core.fiber.Fiber
import spinal.core.sim._
import yavg.YavgCoreParam
import yavg.emu.TopEmulator
import yavg.emu.ctx.mem.MemPlugin
import yavg.rtl.board.tangconsole.TangConsoleYavgTop
import yavg.rtl.core.execute.ExecutePlugin
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.rtl.core.schedule.ScheduleService
import yavg.test.cases._
import yavg.test.trace.{HardTrace, StreamingComparator, Trace, TraceEvent}

import scala.language.postfixOps

class TangConsoleYavgTopRunner(hwGen: => TangConsoleYavgTop, emu: TopEmulator) extends TestRunner {
  val cp = emu.ctx.host[YavgCoreParam]
  val emuMem = emu.ctx.host[MemPlugin]

  val compiledHw = SpinalSimConfig().withVcdWave.compile {
    val hw = hwGen
    Fiber.patch {
      hw.soc.socket.cores.foreach(_.host[RegfileService].getRegfileValue.simPublic())
      hw.soc.socket.cores.foreach(_.host[ScheduleService].getWarpStatusIf.simPublic())
    }
    hw
  }

  val supportedInstrs: Seq[yavg.isa.Instruction] = compiledHw.dut.soc.socket.cores.flatMap(
    _.host.list[ExecutePlugin].flatMap(_.instrs)
  ).toSeq

  protected def doSim(name: String, program: Program): Unit = {
    compiledHw.doSim(name) { dut =>
      emu.reset()

      emuMem.addSupportedInstrs(supportedInstrs)
      program.code.foreach { case (addr, instrs) =>
        emuMem.writeInstrs(addr, instrs)
      }
      program.data.foreach { case (addr, data) =>
        emuMem.write(addr, data)
      }
      emu.run(program.startupPC)

      scribe.Logger.root.withModifier(SimLoggerModifier).replace()

      val cd = dut.clockDomain
      val kernelTimeout = 20_000_000_000L
      var kernelStartTime = 0L
      dut.io.rxp #= true
      cd.forkStimulus(83 ns)
      SimTimeout(kernelTimeout)

      val simTraces = emu.ctx.host.list[Trace[_ <: TraceEvent]]
      val hwTraces = dut.soc.socket.cores.map(_.host.list[HardTrace[_ <: TraceEvent]]).flatten
      val comparators = (simTraces zip hwTraces).map { case (simTrace, hwTrace) =>
        val comparator = new StreamingComparator[TraceEvent](simTrace.events.toSeq.asInstanceOf[Seq[TraceEvent]], 8)
        hwTrace.asInstanceOf[HardTrace[TraceEvent]].subscribe { event =>
          comparator.check(event).foreach { diff =>
            simFailure(s"Trace mismatch: $diff")
          }
        }
        comparator
      }.toSeq

      dut.soc.socket.cores.foreach(
        _.host.list[HardTrace[_]].foreach(_.record())
      )

      val loader = new UartSimDriver(dut.io.rxp, dut.io.txp, cd,
        baudCyclesOverride = Some(7 * 8), baudPeriodOverride = Some(4_648_000L))

      def le32(value: BigInt): Seq[Int] =
        (0 until 4).map(i => ((value >> (8 * i)) & 0xff).toInt)

      def checkResponse(rsp: Seq[Int], status: Int, data: BigInt = 0): Unit = {
        assert(rsp.head == 0x79, s"Bad loader response magic: ${rsp.map(b => f"$b%02x").mkString(" ")}")
        assert(rsp(1) == status, s"Bad loader status: expected 0x$status%02x got 0x${rsp(1)}%02x")
        val rspData = rsp.drop(2).zipWithIndex.foldLeft(BigInt(0)) { case (acc, (byte, i)) =>
          acc | (BigInt(byte) << (8 * i))
        }
        assert(rspData == data, s"Bad loader data: expected 0x${data.toString(16)} got 0x${rspData.toString(16)}")
      }

      def exchange(bytes: Seq[Int]): Seq[Int] = {
        var rsp = Seq.empty[Int]
        val receiver = fork {
          rsp = loader.recvBytes(6)
        }
        loader.sendBytes(bytes)
        receiver.join()
        rsp
      }

      def syncLoader(): Unit = {
        val rsp = exchange(Seq.fill(8)(0x55))
        checkResponse(rsp, 0x55, BigInt("55555555", 16))
      }

      def write32(addr: BigInt, data: BigInt): Unit = {
        val rsp = exchange(Seq(0x59, 0x01) ++ le32(addr) ++ le32(data))
        checkResponse(rsp, 0x00)
      }

      def read32(addr: BigInt): BigInt = {
        val rsp = exchange(Seq(0x59, 0x02) ++ le32(addr))
        assert(rsp.head == 0x79, s"Bad read response magic: ${rsp.map(b => f"$b%02x").mkString(" ")}")
        assert(rsp(1) == 0x00, f"Bad read status: 0x${rsp(1)}%02x")
        rsp.drop(2).zipWithIndex.foldLeft(BigInt(0)) { case (acc, (byte, i)) =>
          acc | (BigInt(byte) << (8 * i))
        }
      }

      def start(startupPC: BigInt, startupArg: BigInt = 0): Unit = {
        val rsp = exchange(Seq(0x59, 0x03) ++ le32(startupPC) ++ le32(startupArg))
        checkResponse(rsp, 0x00)
      }

      def writeBytes(addr: Long, bytes: Array[Byte]): Option[(BigInt, BigInt)] = {
        var first: Option[(BigInt, BigInt)] = None
        var i = 0
        while(i < bytes.length) {
          val word = (0 until 4).foldLeft(BigInt(0)) { case (acc, offset) =>
            val value = if(i + offset < bytes.length) bytes(i + offset) & 0xff else 0
            acc | (BigInt(value) << (8 * offset))
          }
          val curAddr = BigInt(addr + i)
          write32(curAddr, word)
          if(first.isEmpty) first = Some((curAddr, word))
          i += 4
        }
        first
      }

      syncLoader()

      this.logger.info("load init data using UART loader")
      val dataChecks = program.data.flatMap { case (addr, data) => writeBytes(addr, data) }

      this.logger.info("load instructions using UART loader")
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
        assert(actual == expected, s"Loader readback mismatch at 0x${addr.toString(16)}: expected 0x${expected.toString(16)} got 0x${actual.toString(16)}")
      }

      val busyMonitor = fork {
        val schs = dut.soc.socket.cores.map(_.host[ScheduleService])
        cd.waitSamplingWhere(schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSamplingWhere(!schs.map(_.getWarpStatusIf.activeWarps.toBooleans.reduce(_ || _)).reduce(_ || _))
        cd.waitSampling(2000)
        this.logger.info("sim end")
        simSuccess()
      }

      this.logger.info("start kernel using UART loader")
      start(program.startupPC)
      kernelStartTime = simTime()
      SimTimeout(kernelTimeout)

      onSimEnd {
        if (kernelStartTime != 0 && simTime() - kernelStartTime >= kernelTimeout)
          simFailure(s"timeout after ${simTime()}")

        comparators.foreach { comparator =>
          val remaining = comparator.finish()
          assert(remaining.isEmpty, s"Unmatched reference events: ${remaining.mkString(", ")}")
        }
      }

      busyMonitor.join()

      scribe.Logger.resetRoot()
    }
  }
}
