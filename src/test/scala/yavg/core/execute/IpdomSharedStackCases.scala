package yavg.core.execute

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib._

import yavg.rtl.core.execute.SharedStack

class IpdomSharedStackCases extends AnyFlatSpec with Matchers {

  private case class TestItem() extends Bundle {
    val pc = UInt(16 bits)
    val mask = Bits(8 bits)
    val flag = Bool()
  }

  private class SharedStackDut(val partCount: Int, val depth: Int) extends Component {
    val stack = new SharedStack(TestItem(), partCount, depth)
    val io = new Bundle {
      val push = slave(cloneOf(stack.push.flow))
      val pop = slave(cloneOf(stack.pop))
    }

    stack.push << io.push
    stack.pop <> io.pop
  }

  private case class ItemSnap(pc: Int, mask: Int, flag: Boolean)

  private def driveIdle(dut: SharedStackDut): Unit = {
    dut.io.push.valid #= false
    dut.io.push.payload.partId #= 0
    dut.io.push.payload.data.pc #= 0
    dut.io.push.payload.data.mask #= 0
    dut.io.push.payload.data.flag #= false
    dut.io.pop.cmd.valid #= false
    dut.io.pop.cmd.payload #= 0
    dut.io.pop.rsp.ready #= true
  }

  private def readPop(dut: SharedStackDut): ItemSnap = ItemSnap(
    dut.io.pop.rsp.payload.pc.toInt,
    dut.io.pop.rsp.payload.mask.toInt,
    dut.io.pop.rsp.payload.flag.toBoolean
  )

  private def runRandomizedTest(parts: Int, depth: Int, seed: Int, cycles: Int): Unit = {
    SimConfig.compile(new SharedStackDut(parts, depth)).doSim(s"rand_p${parts}_d${depth}") { dut =>
      SimTimeout((cycles * 4 + parts * depth * 4 + 128) * 10L)
      dut.clockDomain.forkStimulus(10)
      driveIdle(dut)
      dut.clockDomain.waitSampling(2)

      val rng = new Random(seed)
      val stacks = Array.fill(parts)(mutable.Stack[ItemSnap]())
      val inFlightPops = mutable.Queue[ItemSnap]()
      var pendingPopPart: Option[Int] = None
      var stalledRsp: Option[ItemSnap] = None
      val resetCycle = cycles / 2

      for (cycle <- 0 until cycles) {
        // Mid-run hardware reset verifies clean reuse over stale RAM contents.
        if (cycle == resetCycle) {
          driveIdle(dut)
          dut.clockDomain.assertReset()
          dut.clockDomain.waitRisingEdge(2)
          dut.clockDomain.deassertReset()
          dut.clockDomain.waitSampling()
          sleep(1)
          stacks.foreach(_.clear())
          inFlightPops.clear()
          pendingPopPart = None
          stalledRsp = None
          dut.io.pop.rsp.valid.toBoolean shouldBe false
        }

        val rspReady = rng.nextInt(100) < 65
        dut.io.pop.rsp.ready #= rspReady

        if (pendingPopPart.isEmpty && rng.nextInt(100) < 65) {
          val nonEmpty = (0 until parts).filter(stacks(_).nonEmpty)
          if (nonEmpty.nonEmpty) pendingPopPart = Some(nonEmpty(rng.nextInt(nonEmpty.size)))
        }
        pendingPopPart match {
          case Some(p) =>
            dut.io.pop.cmd.valid #= true
            dut.io.pop.cmd.payload #= p
          case None =>
            dut.io.pop.cmd.valid #= false
        }

        sleep(1)
        val popWillFire = pendingPopPart.isDefined && dut.io.pop.cmd.ready.toBoolean
        val blockedPart = if (popWillFire) pendingPopPart else None
        val pushCandidates =
          (0 until parts).filter(p => stacks(p).size < depth && !blockedPart.contains(p))
        val pushAction =
          if (pushCandidates.nonEmpty && rng.nextInt(100) < 65) {
            val p = pushCandidates(rng.nextInt(pushCandidates.size))
            Some((p, ItemSnap(rng.nextInt(0x10000), rng.nextInt(0x100), rng.nextBoolean())))
          } else None

        pushAction match {
          case Some((p, item)) =>
            dut.io.push.valid #= true
            dut.io.push.payload.partId #= p
            dut.io.push.payload.data.pc #= item.pc
            dut.io.push.payload.data.mask #= item.mask
            dut.io.push.payload.data.flag #= item.flag
          case None =>
            dut.io.push.valid #= false
        }

        dut.clockDomain.waitSampling()

        val rspValid = dut.io.pop.rsp.valid.toBoolean
        val rspFired = rspValid && rspReady
        val cmdFired = pendingPopPart.isDefined && dut.io.pop.cmd.ready.toBoolean
        cmdFired shouldBe popWillFire

        stalledRsp.foreach { prev =>
          rspValid shouldBe true
          readPop(dut) shouldBe prev
        }
        stalledRsp = if (rspValid && !rspReady) Some(readPop(dut)) else None

        if (rspFired) {
          inFlightPops.nonEmpty shouldBe true
          readPop(dut) shouldBe inFlightPops.dequeue()
        }
        if (cmdFired) {
          inFlightPops.enqueue(stacks(pendingPopPart.get).pop())
          pendingPopPart = None
        }
        pushAction.foreach { case (p, item) => stacks(p).push(item) }
      }

      // Pop and verify every remaining item across all partitions to confirm full LIFO state.
      dut.io.push.valid #= false
      dut.io.pop.rsp.ready #= true
      while (pendingPopPart.isDefined || stacks.exists(_.nonEmpty) || inFlightPops.nonEmpty) {
        if (pendingPopPart.isEmpty) {
          pendingPopPart = (0 until parts).find(stacks(_).nonEmpty)
        }
        pendingPopPart match {
          case Some(p) =>
            dut.io.pop.cmd.valid #= true
            dut.io.pop.cmd.payload #= p
          case None =>
            dut.io.pop.cmd.valid #= false
        }
        dut.clockDomain.waitSampling()
        if (dut.io.pop.rsp.valid.toBoolean) {
          inFlightPops.nonEmpty shouldBe true
          readPop(dut) shouldBe inFlightPops.dequeue()
        }
        if (pendingPopPart.isDefined && dut.io.pop.cmd.ready.toBoolean) {
          inFlightPops.enqueue(stacks(pendingPopPart.get).pop())
          pendingPopPart = None
        }
      }
      dut.io.pop.cmd.valid #= false
      dut.clockDomain.waitSampling()
      dut.io.pop.rsp.valid.toBoolean shouldBe false
    }
  }

  behavior of "SharedStack"

  for ((p, d) <- Seq((1, 1), (2, 3), (8, 8))) {
    it should s"match reference model under random backpressure for partCount=$p depth=$d" in {
      runRandomizedTest(parts = p, depth = d, seed = 200 + p * 17 + d, cycles = 400)
    }
  }
}
