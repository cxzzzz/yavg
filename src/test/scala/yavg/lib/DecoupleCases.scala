package yavg.lib

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.misc.pipeline._

import yavg.rtl.lib.StreamExt._
import yavg.rtl.lib.pipeline.PipelineArea

class DecoupleCases extends AnyFlatSpec with Matchers {

  private def verifyDecoupleBehavior(
      name: String,
      dutFactory: () => Component {
        val io: Bundle {
          val in: Stream[UInt]
          val out: Stream[UInt]
        }
      }
  ): Unit = {
    SimConfig.compile(dutFactory()).doSim(name) { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.in.valid #= false
      dut.io.in.payload #= 0
      dut.io.out.ready #= false
      dut.clockDomain.waitSampling()

      // Combinational isolation: out.valid stays false even when in.valid rises, and in.ready stays true when out.ready is false.
      dut.io.in.valid #= true
      dut.io.in.payload #= 0x11
      sleep(1)
      dut.io.in.ready.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe false

      // Push 2 elements under full backpressure -> FIFO fills at depth 2.
      dut.clockDomain.waitSampling()
      dut.io.in.payload #= 0x22
      sleep(1)
      dut.io.in.ready.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x11

      dut.clockDomain.waitSampling()
      dut.io.in.payload #= 0x33
      sleep(1)
      dut.io.in.ready.toBoolean shouldBe false
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x11

      // Raising out.ready does NOT combinationally raise in.ready (ready path is broken).
      dut.io.out.ready #= true
      sleep(1)
      dut.io.in.ready.toBoolean shouldBe false

      // Pop 0x11 -> next cycle 0x22 is presented and space opens for 0x33.
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x22
      dut.io.in.ready.toBoolean shouldBe true

      // Full-throughput streaming (1 item/cycle) + randomized backpressure stress.
      val expected = mutable.Queue[Int](0x22)
      val rng = new Random(0x5eed)
      var nextVal = 0x33
      var sent = 0
      val total = 128

      while (sent < total || expected.nonEmpty) {
        val driveIn = sent < total && rng.nextInt(100) < 70
        val driveOut = rng.nextInt(100) < 70
        dut.io.in.valid #= driveIn
        dut.io.in.payload #= nextVal & 0xffff
        dut.io.out.ready #= driveOut
        sleep(1)

        val pushFire = driveIn && dut.io.in.ready.toBoolean
        val popFire = driveOut && dut.io.out.valid.toBoolean
        if (popFire) {
          dut.io.out.payload.toInt shouldBe expected.dequeue()
        }
        if (pushFire) {
          expected.enqueue(nextVal & 0xffff)
          nextVal += 1
          sent += 1
        }
        dut.clockDomain.waitSampling()
      }
    }
  }

  "StreamExt.decouple" should "isolate valid/ready combinationally with depth-2 full throughput" in {
    class Dut extends Component {
      val io = new Bundle {
        val in = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
      }
      io.out << io.in.decouple()
    }
    verifyDecoupleBehavior("stream_decouple", () => new Dut)
  }

  "DecoupleL" should "isolate valid/ready combinationally across pipeline nodes" in {
    class Dut extends Component {
      val io = new Bundle {
        val in = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
      }
      val pipe = new PipelineArea {
        val DATA = Payload(UInt(16 bits))
        val up, down = Node()
        up >> DecoupleL() >> down
        up.driveFrom(io.in)((n, d) => n(DATA) := d)
        down.driveTo(io.out)((o, n) => o := n(DATA))
        build()
      }
    }
    verifyDecoupleBehavior("pipeline_decouple_link", () => new Dut)
  }
}
