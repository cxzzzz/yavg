package yavg.lib

import scala.collection.mutable
import scala.util.Random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.sim._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.{CtrlArea, FlowSink, StreamSink}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}
import yavg.rtl.socket.KernelLauncher

class CtrlSinkCases extends AnyFlatSpec with Matchers {

  private case class Packet() extends Bundle {
    val id = UInt(4 bits)
    val data = UInt(16 bits)
  }

  "StreamSink" should "arbitrate across priority groups, round-robin within a group, and hold lock under backpressure" in {
    class Dut extends Component {
      val io = new Bundle {
        val hi0 = slave Stream Packet()
        val hi1 = slave Stream Packet()
        val lo = slave Stream Packet()
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      sink << io.lo
      sink.withPriority(1) << io.hi0
      sink.withPriority(1) << io.hi1
      io.out << sink.stream
    }

    SimConfig.compile(new Dut).doSim("stream_sink_arb_lock") { dut =>
      SimTimeout(2000)
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      dut.io.hi0.valid #= false; dut.io.hi0.id #= 1; dut.io.hi0.data #= 0x1001
      dut.io.hi1.valid #= false; dut.io.hi1.id #= 2; dut.io.hi1.data #= 0x1002
      dut.io.lo.valid #= false; dut.io.lo.id #= 3; dut.io.lo.data #= 0x3003
      dut.io.out.ready #= true
      cd.waitSampling()

      // Priority group 1 strictly beats group 0 and round-robins fairly between hi0 / hi1.
      dut.io.hi0.valid #= true
      dut.io.hi1.valid #= true
      dut.io.lo.valid #= true
      val seenHi = mutable.ArrayBuffer[Int]()
      for (_ <- 0 until 6) {
        sleep(1)
        dut.io.out.valid.toBoolean shouldBe true
        seenHi += dut.io.out.id.toInt
        cd.waitSampling()
      }
      seenHi.toSet shouldBe Set(1, 2)
      for (i <- 1 until seenHi.length) seenHi(i) should not be seenHi(i - 1)

      // Wait for each hi input to handshake before dropping valid (respecting Stream protocol).
      var hi0Active = true
      var hi1Active = true
      while (hi0Active || hi1Active) {
        sleep(1)
        val fire0 = hi0Active && dut.io.hi0.ready.toBoolean
        val fire1 = hi1Active && dut.io.hi1.ready.toBoolean
        cd.waitSampling()
        if (fire0) { dut.io.hi0.valid #= false; hi0Active = false }
        if (fire1) { dut.io.hi1.valid #= false; hi1Active = false }
      }

      // Backpressure lock: once lo is selected under !out.ready, asserting hi0 must not preempt lo.
      dut.io.out.ready #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      cd.waitSampling()

      dut.io.hi0.valid #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      dut.io.out.data.toInt shouldBe 0x3003

      dut.io.out.ready #= true
      cd.waitSampling()
      dut.io.lo.valid #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 1
      cd.waitSampling()
    }
  }

  "CtrlArea and CtrlLink" should "deliver async multi-puts exactly-once under backpressure and suppress FlowSink on cancel" in {
    class Dut extends Component {
      val io = new Bundle {
        val up = slave Stream UInt(16 bits)
        val cancel = in Bool ()
        val outA = master Stream Packet()
        val outB = master Stream Packet()
        val committed = master Flow UInt(16 bits)
      }

      val mid = Stream(UInt(16 bits))
      val sideSink = FlowSink(UInt(16 bits))
      io.committed << sideSink.flow

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >-> ctrl
        inNode.driveFrom(io.up) { (n, d) => n(dataKey) := d }

        val stage = new ctrl.Area {
          throwWhen(io.cancel)
          when(this(dataKey) =/= 0) {
            put(sideSink)(_ := this(dataKey))
          }
          ctrl.down.driveTo(mid) { (o, _) => o := this(dataKey) }
        }
      }
      pipe.build()

      val sinkA = StreamSink(Packet())
      val sinkB = StreamSink(Packet())
      io.outA << sinkA.stream
      io.outB << sinkB.stream

      val fanout = new CtrlArea {
        val v = get(mid)
        put(sinkA)(id = U(1, 4 bits), data = v)
        put(sinkB)(id = U(2, 4 bits), data = v + 1)
      }
    }

    SimConfig.compile(new Dut).doSim("ctrl_async_multiput_and_cancel") { dut =>
      SimTimeout(20000)
      val cd = dut.clockDomain
      cd.forkStimulus(10)
      dut.io.up.valid #= false
      dut.io.up.payload #= 0
      dut.io.cancel #= false
      dut.io.outA.ready #= true
      dut.io.outB.ready #= true
      cd.waitSampling()

      // 1. Cancelled transaction must not emit FlowSink or downstream outputs.
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0055
      cd.waitSampling()
      dut.io.up.valid #= false
      dut.io.cancel #= true
      sleep(1)
      dut.io.committed.valid.toBoolean shouldBe false
      cd.waitSampling()
      dut.io.cancel #= false
      cd.waitSampling(2)
      dut.io.outA.valid.toBoolean shouldBe false
      dut.io.outB.valid.toBoolean shouldBe false

      // 2. Randomized asymmetric backpressure: every non-zero input fires committed, outA, outB exactly once.
      val rng = new Random(0x4242)
      val total = 48
      val expCommitted = mutable.Queue[Int]()
      val expA = mutable.Queue[Int]()
      val expB = mutable.Queue[Int]()
      var nextVal = 1
      var pendingIn: Option[Int] = None

      while (nextVal <= total || pendingIn.isDefined || expA.nonEmpty || expB.nonEmpty) {
        if (pendingIn.isEmpty && nextVal <= total && rng.nextInt(100) < 60) {
          pendingIn = Some(nextVal)
          nextVal += 1
        }
        pendingIn match {
          case Some(v) => dut.io.up.valid #= true; dut.io.up.payload #= v
          case None    => dut.io.up.valid #= false
        }
        val rdyA = rng.nextInt(100) < 45
        val rdyB = rng.nextInt(100) < 45
        dut.io.outA.ready #= rdyA
        dut.io.outB.ready #= rdyB

        sleep(1)
        val inFire = pendingIn.isDefined && dut.io.up.ready.toBoolean
        val commFire = dut.io.committed.valid.toBoolean
        val fireA = dut.io.outA.valid.toBoolean && rdyA
        val fireB = dut.io.outB.valid.toBoolean && rdyB

        if (inFire) {
          val v = pendingIn.get
          expCommitted.enqueue(v)
          expA.enqueue(v)
          expB.enqueue(v + 1)
          pendingIn = None
        }
        if (commFire) dut.io.committed.payload.toInt shouldBe expCommitted.dequeue()
        if (fireA) {
          dut.io.outA.id.toInt shouldBe 1
          dut.io.outA.data.toInt shouldBe expA.dequeue()
        }
        if (fireB) {
          dut.io.outB.id.toInt shouldBe 2
          dut.io.outB.data.toInt shouldBe expB.dequeue()
        }
        cd.waitSampling()
      }
      expCommitted shouldBe empty
    }
  }

  "KernelLauncher (CtrlState)" should "drain caches, launch cores synchronously, and cleanly handle consecutive runs" in {
    SimConfig.compile(new KernelLauncher(xlen = 32, coreNum = 2, cacheNum = 2)).doSim("kernel_launcher_relaunch") {
      dut =>
        SimTimeout(5000)
        val cd = dut.clockDomain
        cd.forkStimulus(10)
        dut.io.baseDcrs.valid #= false
        dut.io.baseDcrs.startupPC #= 0
        dut.io.baseDcrs.startupArg #= 0
        dut.io.cores.foreach(_.ready #= true)
        dut.io.cacheInvs.foreach(_.ready #= false)
        cd.waitSampling()

        for ((pc, arg, invDelays) <- Seq((0x1000L, 0xaaaaL, Seq(1, 4)), (0x2000L, 0xbbbbL, Seq(3, 1)))) {
          val invCounts = Array.fill(2)(0)
          val coreLaunches = Array.fill(2)(0)

          dut.io.baseDcrs.valid #= true
          dut.io.baseDcrs.startupPC #= pc
          dut.io.baseDcrs.startupArg #= arg
          cd.waitSamplingWhere(dut.io.baseDcrs.ready.toBoolean)
          dut.io.baseDcrs.valid #= false

          // Drive staggered cache invalidation completions; neither core may launch early.
          dut.io.cores(0).ready #= true
          dut.io.cores(1).ready #= false
          var cycle = 0
          while (invCounts.exists(_ == 0)) {
            for (i <- 0 until 2) dut.io.cacheInvs(i).ready #= (cycle >= invDelays(i))
            sleep(1)
            dut.io.baseDcrs.ready.toBoolean shouldBe false
            dut.io.cores.foreach(_.valid.toBoolean shouldBe false)
            for (i <- 0 until 2) {
              if (dut.io.cacheInvs(i).valid.toBoolean && dut.io.cacheInvs(i).ready.toBoolean) {
                invCounts(i) += 1
              }
            }
            cd.waitSampling()
            cycle += 1
          }
          dut.io.cacheInvs.foreach(_.ready #= false)
          invCounts shouldBe Array(1, 1)

          // Staggered core readiness: exclude-self keeps core 0 silent while core 1 is not ready.
          sleep(1)
          dut.io.cores(0).valid.toBoolean shouldBe false
          dut.io.cores(1).valid.toBoolean shouldBe true
          dut.io.cores(1).startupPC.toLong shouldBe pc
          dut.io.cores(1).startupArg.toLong shouldBe arg
          cd.waitSampling()

          // Both cores ready -> synchronous atomic launch on both cores.
          dut.io.cores(1).ready #= true
          sleep(1)
          for (i <- 0 until 2) {
            dut.io.cores(i).valid.toBoolean shouldBe true
            dut.io.cores(i).startupPC.toLong shouldBe pc
            dut.io.cores(i).startupArg.toLong shouldBe arg
            coreLaunches(i) += 1
          }
          cd.waitSampling()
          coreLaunches shouldBe Array(1, 1)

          // Hold one core busy: launcher must stay busy and keep cacheInvs / cores silent.
          dut.io.cores(0).ready #= false
          dut.io.cores(1).ready #= true
          for (_ <- 0 until 3) {
            sleep(1)
            dut.io.baseDcrs.ready.toBoolean shouldBe false
            dut.io.cacheInvs.foreach(_.valid.toBoolean shouldBe false)
            dut.io.cores.foreach(_.valid.toBoolean shouldBe false)
            cd.waitSampling()
          }

          // Cores finish -> launcher returns to idle ready for the next run.
          dut.io.cores(0).ready #= true
          cd.waitSampling()
          sleep(1)
          dut.io.baseDcrs.ready.toBoolean shouldBe true
        }
    }
  }
}
