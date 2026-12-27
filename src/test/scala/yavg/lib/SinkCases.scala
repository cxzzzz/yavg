package yavg.lib

import scala.collection.mutable

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.lib._
import spinal.lib.misc.pipeline.{Node, Payload}

import yavg.rtl.lib.{FlowSink, StreamSink}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}
import yavg.rtl.lib.plugin.{FiberComponent, FiberPlugin}
import yavg.rtl.lib.plugin.PluginHierarchy._

class SinkCases extends AnyFlatSpec with Matchers {

  private case class Packet() extends Bundle {
    val id = UInt(4 bits)
    val data = UInt(16 bits)
  }

  private def simConfig = SimConfig

  // ---------------------------------------------------------------------------
  // FlowSink
  // ---------------------------------------------------------------------------

  "FlowSink" should "stay idle with 0 inputs" in {
    class Dut extends Component {
      val io = new Bundle {
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      io.out << sink.flow
    }

    simConfig.compile(new Dut).doSim("flow_sink_0") { dut =>
      dut.clockDomain.forkStimulus(10)
      for (_ <- 0 until 5) {
        dut.clockDomain.waitSampling()
        dut.io.out.valid.toBoolean shouldBe false
      }
    }
  }

  it should "direct-connect 1 input and trigger onFire (including unconditional top-level call)" in {
    class Dut extends Component {
      val io = new Bundle {
        val en = in Bool ()
        val id = in UInt (4 bits)
        val data = in UInt (16 bits)
        val fired = out Bool ()
        val outId = out UInt (4 bits)
        val outData = out UInt (16 bits)
        val alwaysOut = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      val regFired = RegInit(False)
      val regId = Reg(UInt(4 bits)) init 0
      val regData = Reg(UInt(16 bits)) init 0

      regFired := False
      sink.onFire { p =>
        regFired := True
        regId := p.id
        regData := p.data
      }

      val tap = sink.put(io.en) { p =>
        p.id := io.id
        p.data := io.data
      }
      spinal.core.assert(tap.valid === io.en)

      val alwaysSink = FlowSink(Packet())
      alwaysSink.put { p =>
        p.id := io.id
        p.data := io.data
      }
      io.alwaysOut << alwaysSink.flow

      io.fired := regFired
      io.outId := regId
      io.outData := regData
    }

    simConfig.compile(new Dut).doSim("flow_sink_1") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.en #= false
      dut.io.id #= 0
      dut.io.data #= 0
      dut.clockDomain.waitSampling(2)
      dut.io.fired.toBoolean shouldBe false
      dut.io.alwaysOut.valid.toBoolean shouldBe true

      dut.io.en #= true
      dut.io.id #= 5
      dut.io.data #= 0x1234
      dut.clockDomain.waitSampling()
      dut.io.en #= false
      dut.clockDomain.waitSampling()
      dut.io.fired.toBoolean shouldBe true
      dut.io.outId.toInt shouldBe 5
      dut.io.outData.toInt shouldBe 0x1234
      dut.io.alwaysOut.id.toInt shouldBe 5
      dut.io.alwaysOut.data.toInt shouldBe 0x1234

      dut.clockDomain.waitSampling()
      dut.io.fired.toBoolean shouldBe false
    }
  }

  it should "merge N mutually exclusive inputs across nested when/otherwise, switch, <<, and translateFrom" in {
    class Dut extends Component {
      val io = new Bundle {
        val sel = in UInt (3 bits)
        val gate = in Bool ()
        val base = in UInt (16 bits)
        val ext = slave Flow Packet()
        val rawFlow = slave Flow UInt(16 bits)
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())

      // Sibling when / elsewhen on the same sink
      when(io.sel === 1) {
        val localData = io.base + 10
        val localCond = io.gate
        sink.put(localCond) { p =>
          p.id := 1
          p.data := localData
        }
      } elsewhen (io.sel === 2) {
        val localData = io.base + 20
        sink.put { p =>
          p.id := 2
          p.data := localData
        }
      }

      // switch/is + conditional << and translateFrom
      switch(io.sel) {
        is(3) {
          val shifted = (io.base << 1).resized
          sink.put { p =>
            p.id := 3
            p.data := shifted
          }
        }
        is(4) {
          sink << io.ext
        }
        is(5) {
          sink.translateFrom(io.rawFlow) { (dst, v) =>
            dst.id := 5
            dst.data := v + 1
          }
        }
      }

      io.out << sink.flow
    }

    simConfig.compile(new Dut).doSim("flow_sink_n") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.sel #= 0
      dut.io.gate #= false
      dut.io.base #= 0
      dut.io.ext.valid #= false
      dut.io.ext.id #= 0
      dut.io.ext.data #= 0
      dut.io.rawFlow.valid #= false
      dut.io.rawFlow.payload #= 0
      dut.clockDomain.waitSampling()
      dut.io.out.valid.toBoolean shouldBe false

      // sel=1 with gate=false -> must not fire
      dut.io.sel #= 1
      dut.io.gate #= false
      dut.io.base #= 100
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe false

      // sel=1 with gate=true -> fires with base + 10
      dut.io.gate #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 1
      dut.io.out.data.toInt shouldBe 110
      dut.clockDomain.waitSampling()

      // sel=2 sibling elsewhen -> fires with base + 20
      dut.io.sel #= 2
      dut.io.gate #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 2
      dut.io.out.data.toInt shouldBe 120
      dut.clockDomain.waitSampling()

      // sel=3 via switch -> fires with base << 1
      dut.io.sel #= 3
      dut.io.base #= 0x0021
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      dut.io.out.data.toInt shouldBe 0x0042
      dut.clockDomain.waitSampling()

      // Conditional << gated off when sel != 4
      dut.io.sel #= 0
      dut.io.ext.valid #= true
      dut.io.ext.id #= 9
      dut.io.ext.data #= 0xabcd
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe false

      // sel=4 -> conditional << forwards ext
      dut.io.sel #= 4
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 9
      dut.io.out.data.toInt shouldBe 0xabcd
      dut.clockDomain.waitSampling()

      // sel=5 -> conditional translateFrom forwards rawFlow
      dut.io.sel #= 5
      dut.io.ext.valid #= false
      dut.io.rawFlow.valid #= true
      dut.io.rawFlow.payload #= 0x00fe
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 5
      dut.io.out.data.toInt shouldBe 0x00ff
      dut.clockDomain.waitSampling()

      dut.io.sel #= 0
      dut.io.rawFlow.valid #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe false
    }
  }

  it should "trigger assertion when two FlowSink inputs overlap on the same cycle" in {
    class Dut extends Component {
      val io = new Bundle {
        val en0 = in Bool ()
        val en1 = in Bool ()
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      sink.put(io.en0) { p =>
        p.id := 0
        p.data := 1
      }
      sink.put(io.en1) { p =>
        p.id := 1
        p.data := 2
      }
      io.out << sink.flow
    }

    val compiled = simConfig.compile(new Dut)
    intercept[Throwable] {
      compiled.doSim("flow_sink_overlap") { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.en0 #= true
        dut.io.en1 #= true
        dut.clockDomain.waitSampling(2)
      }
    }
  }

  it should "fail elaboration if a Bundle field is left unassigned in put" in {
    class DutUncond extends Component {
      val io = new Bundle {
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      sink.put { p =>
        p.id := 1
      }
      io.out << sink.flow
    }

    class DutCond extends Component {
      val io = new Bundle {
        val en = in Bool ()
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      sink.put(io.en) { p =>
        p.id := 1
      }
      io.out << sink.flow
    }

    intercept[SpinalExit] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new DutUncond)
    }
    intercept[SpinalExit] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new DutCond)
    }
  }

  it should "reject registrations after Fiber.patch" in {
    class Dut extends Component {
      val io = new Bundle {
        val out = master Flow Packet()
      }
      val sink = FlowSink(Packet())
      io.out << sink.flow
      Fiber.check {
        sink.put { p =>
          p.id := 0
          p.data := 0
        }
      }
    }

    intercept[Throwable] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new Dut)
    }
  }

  // ---------------------------------------------------------------------------
  // StreamSink
  // ---------------------------------------------------------------------------

  "StreamSink" should "stay idle with 0 inputs" in {
    class Dut extends Component {
      val io = new Bundle {
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      io.out << sink.stream
    }

    simConfig.compile(new Dut).doSim("stream_sink_0") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.out.ready #= true
      for (_ <- 0 until 5) {
        dut.clockDomain.waitSampling()
        dut.io.out.valid.toBoolean shouldBe false
      }
    }
  }

  it should "direct-connect 1 input with ready independent of valid" in {
    class Dut extends Component {
      val io = new Bundle {
        val trigger = slave(Event)
        val id = in UInt (4 bits)
        val data = in UInt (16 bits)
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      sink.driveFrom(io.trigger) { p =>
        p.id := io.id
        p.data := io.data
      }
      io.out << sink.stream
    }

    simConfig.compile(new Dut).doSim("stream_sink_1") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.trigger.valid #= false
      dut.io.id #= 3
      dut.io.data #= 0xbeef
      dut.io.out.ready #= false
      sleep(1)
      dut.io.trigger.ready.toBoolean shouldBe false

      // ready must follow out.ready even while trigger.valid == false
      dut.io.out.ready #= true
      sleep(1)
      dut.io.trigger.ready.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe false

      dut.io.trigger.valid #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      dut.io.out.data.toInt shouldBe 0xbeef
      dut.clockDomain.waitSampling()
    }
  }

  it should "support FSM put, conditional driveFrom/translateFrom (continueWhen), and << with priority ordering" in {
    class Dut extends Component {
      val io = new Bundle {
        val startFsm = in Bool ()
        val fsmDone = out Bool ()
        val gate = in Bool ()
        val rawIn = slave Stream UInt(16 bits)
        val in2 = slave Stream Packet()
        val dst = master Stream Packet()
      }
      val sink = StreamSink(Packet())

      // Caller 2 (lowest priority 0, registered first to prove priority beats registration order): <<
      sink << io.in2

      // Caller 0 (highest priority 2): FSM using StreamSink.withPriority.put directly without dummy Event
      val fsmBusy = RegInit(False)
      val fsmDone = RegInit(False)
      fsmDone := False
      when(!fsmBusy && io.startFsm) {
        fsmBusy := True
      }
      when(fsmBusy) {
        val req = sink.withPriority(2).put { p =>
          p.id := 0
          p.data := 0x0010
        }
        when(req.fire) {
          fsmBusy := False
          fsmDone := True
        }
      }
      io.fsmDone := fsmDone

      // Caller 1 (middle priority 1): conditional translateFrom (stalls rawIn when gate == false)
      when(io.gate) {
        val offset = U(0x0100, 16 bits)
        sink.withPriority(1).translateFrom(io.rawIn) { (p, d) =>
          p.id := 1
          p.data := d + offset
        }
      }

      io.dst << sink.stream
    }

    simConfig.compile(new Dut).doSim("stream_sink_lower_first") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.startFsm #= false
      dut.io.gate #= false
      dut.io.rawIn.valid #= true
      dut.io.rawIn.payload #= 0x0020
      dut.io.in2.valid #= false
      dut.io.in2.id #= 2
      dut.io.in2.data #= 0x0030
      dut.io.dst.ready #= true
      dut.clockDomain.waitSampling()

      // gate == false -> rawIn must be stalled (ready=false, dst.valid=false)
      sleep(1)
      dut.io.rawIn.ready.toBoolean shouldBe false
      dut.io.dst.valid.toBoolean shouldBe false

      // Start FSM first (fsmBusy becomes True on the next clock edge), then enable gate + in2 together
      dut.io.startFsm #= true
      dut.io.dst.ready #= false
      dut.clockDomain.waitSampling()
      dut.io.startFsm #= false
      dut.io.gate #= true
      dut.io.in2.valid #= true

      // FSM (idx 0) wins priority while backpressured; none fire yet
      sleep(1)
      dut.io.dst.valid.toBoolean shouldBe true
      dut.io.dst.id.toInt shouldBe 0
      dut.io.rawIn.ready.toBoolean shouldBe false
      dut.io.in2.ready.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
      dut.io.fsmDone.toBoolean shouldBe false

      // Release backpressure: idx 0 (FSM) fires first and completes
      dut.io.dst.ready #= true
      sleep(1)
      dut.io.dst.id.toInt shouldBe 0
      dut.io.dst.data.toInt shouldBe 0x0010
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.fsmDone.toBoolean shouldBe true

      // Next cycle: idx 1 (translateFrom) wins over idx 2
      dut.io.rawIn.ready.toBoolean shouldBe true
      dut.io.in2.ready.toBoolean shouldBe false
      dut.io.dst.id.toInt shouldBe 1
      dut.io.dst.data.toInt shouldBe 0x0120
      dut.clockDomain.waitSampling()

      // Drop rawIn: idx 2 (<<) wins and fires
      dut.io.rawIn.valid #= false
      sleep(1)
      dut.io.in2.ready.toBoolean shouldBe true
      dut.io.dst.id.toInt shouldBe 2
      dut.io.dst.data.toInt shouldBe 0x0030
      dut.clockDomain.waitSampling()
    }
  }

  it should "arbitrate fairly among equal-priority callers and support freeRun().onFire" in {
    class Dut extends Component {
      val io = new Bundle {
        val t0 = slave(Event)
        val t1 = slave(Event)
        val fired = out Bool ()
        val lastId = out UInt (4 bits)
        val lastData = out UInt (16 bits)
      }
      val sink = StreamSink(Packet()).freeRun()
      val regFired = RegInit(False)
      val regId = Reg(UInt(4 bits)) init 0
      val regData = Reg(UInt(16 bits)) init 0

      regFired := False
      sink.onFire { p =>
        regFired := True
        regId := p.id
        regData := p.data
      }

      sink.driveFrom(io.t0) { p =>
        p.id := 0
        p.data := 0xaaaa
      }
      sink.driveFrom(io.t1) { p =>
        p.id := 1
        p.data := 0xbbbb
      }

      io.fired := regFired
      io.lastId := regId
      io.lastData := regData
    }

    simConfig.compile(new Dut).doSim("stream_sink_rr_freerun") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.t0.valid #= true
      dut.io.t1.valid #= true
      val observed = mutable.ArrayBuffer[Int]()
      for (_ <- 0 until 6) {
        dut.clockDomain.waitSampling()
        if (dut.io.fired.toBoolean) {
          observed += dut.io.lastId.toInt
        }
      }
      observed.length should be >= 4
      for (i <- 1 until observed.length) {
        observed(i) should not be observed(i - 1)
      }
    }
  }

  it should "arbitrate strictly across priority groups, round-robin within groups, and hold lock under backpressure" in {
    class Dut extends Component {
      val io = new Bundle {
        val hi0 = slave Stream Packet()
        val hi1 = slave Stream Packet()
        val mid0 = slave Stream Packet()
        val mid1 = slave Stream Packet()
        val lo = slave Stream Packet()
        val ctrlIn = slave Stream UInt(16 bits)
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())

      // Deliberately register lower priorities before higher ones and include negative priority.
      sink.withPriority(-1) << io.lo
      sink << io.mid0
      sink << io.mid1
      sink.withPriority(1) << io.hi0
      sink.withPriority(1) << io.hi1

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >> ctrl
        ctrl.down.ready := True
        inNode.driveFrom(io.ctrlIn) { (n, d) => n(dataKey) := d }
        val stage = new ctrl.Area {
          put(sink.withPriority(2))(id = U(9, 4 bits), data = this(dataKey))
        }
      }
      pipe.build()

      io.out << sink.stream
    }

    simConfig.compile(new Dut).doSim("stream_sink_priority_groups") { dut =>
      dut.clockDomain.forkStimulus(10)
      def idleAll(): Unit = {
        dut.io.hi0.valid #= false
        dut.io.hi1.valid #= false
        dut.io.mid0.valid #= false
        dut.io.mid1.valid #= false
        dut.io.lo.valid #= false
        dut.io.ctrlIn.valid #= false
      }
      idleAll()
      dut.io.hi0.id #= 1; dut.io.hi0.data #= 0x1001
      dut.io.hi1.id #= 2; dut.io.hi1.data #= 0x1002
      dut.io.mid0.id #= 3; dut.io.mid0.data #= 0x2003
      dut.io.mid1.id #= 4; dut.io.mid1.data #= 0x2004
      dut.io.lo.id #= 5; dut.io.lo.data #= 0x3005
      dut.io.ctrlIn.payload #= 0x9009
      dut.io.out.ready #= true
      dut.clockDomain.waitSampling()

      // 1. Highest priority CtrlLink.put (prio 2) beats everything else
      dut.io.ctrlIn.valid #= true
      dut.io.hi0.valid #= true
      dut.io.mid0.valid #= true
      dut.io.lo.valid #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 9
      dut.io.out.data.toInt shouldBe 0x9009
      dut.clockDomain.waitSampling()
      dut.io.ctrlIn.valid #= false

      // 2. Priority 1 group strictly beats prio 0 and -1, and round-robins between hi0/hi1
      dut.io.hi0.valid #= true
      dut.io.hi1.valid #= true
      dut.io.mid0.valid #= true
      dut.io.mid1.valid #= true
      dut.io.lo.valid #= true
      val hiSeq = mutable.ArrayBuffer[Int]()
      for (_ <- 0 until 4) {
        sleep(1)
        hiSeq += dut.io.out.id.toInt
        dut.clockDomain.waitSampling()
      }
      hiSeq.toSet shouldBe Set(1, 2)
      for (i <- 1 until hiSeq.length) {
        hiSeq(i) should not be hiSeq(i - 1)
      }

      // 3. Drop prio 1 -> prio 0 group beats prio -1 and round-robins between mid0/mid1
      dut.io.hi0.valid #= false
      dut.io.hi1.valid #= false
      val midSeq = mutable.ArrayBuffer[Int]()
      for (_ <- 0 until 4) {
        sleep(1)
        midSeq += dut.io.out.id.toInt
        dut.clockDomain.waitSampling()
      }
      midSeq.toSet shouldBe Set(3, 4)
      for (i <- 1 until midSeq.length) {
        midSeq(i) should not be midSeq(i - 1)
      }

      // 4. Drop prio 0 -> prio -1 wins; verify backpressure holds payload even if prio 2 asserts mid-stall
      dut.io.mid0.valid #= false
      dut.io.mid1.valid #= false
      dut.io.out.ready #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 5
      dut.clockDomain.waitSampling()

      dut.io.ctrlIn.valid #= true
      sleep(1)
      dut.io.out.id.toInt shouldBe 5 // transactionLock keeps lo stable until fired
      dut.io.out.ready #= true
      dut.clockDomain.waitSampling()

      // After lo fires, prio 2 takes over immediately
      sleep(1)
      dut.io.out.id.toInt shouldBe 9
      dut.clockDomain.waitSampling()
    }
  }

  it should "fail elaboration on unassigned stream.ready, missing Bundle field, or post-patch registration" in {
    class DutNoReady extends Component {
      val io = new Bundle {
        val t0 = slave(Event)
        val seen = out Bool ()
      }
      val sink = StreamSink(Packet())
      val regSeen = RegInit(False)
      sink.onFire { _ =>
        regSeen := True
      }
      sink.driveFrom(io.t0) { p =>
        p.id := 0
        p.data := 0
      }
      io.seen := regSeen
    }

    class DutMissingField extends Component {
      val io = new Bundle {
        val t0 = slave(Event)
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      sink.driveFrom(io.t0) { p =>
        p.id := 0
      }
      io.out << sink.stream
    }

    class DutPostPatch extends Component {
      val io = new Bundle {
        val t0 = slave(Event)
        val out = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      io.out << sink.stream
      Fiber.check {
        sink.driveFrom(io.t0) { p =>
          p.id := 0
          p.data := 0
        }
      }
    }

    intercept[SpinalExit] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new DutNoReady)
    }
    intercept[SpinalExit] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new DutMissingField)
    }
    intercept[Throwable] {
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new DutPostPatch)
    }
  }

  it should "preserve enclosing ResetArea ClockDomain inside Fiber.patch" in {
    class Dut extends Component {
      val io = new Bundle {
        val softReset = in Bool ()
        val t0 = slave(Event)
        val t1 = slave(Event)
        val out = master Stream Packet()
      }
      val area = new ResetArea(io.softReset, cumulative = true) {
        val sink = StreamSink(Packet())
        sink.driveFrom(io.t0) { p =>
          p.id := 0
          p.data := 0x00a0
        }
        sink.driveFrom(io.t1) { p =>
          p.id := 1
          p.data := 0x00b1
        }
      }
      io.out << area.sink.stream
    }

    simConfig.compile(new Dut).doSim("stream_sink_reset_area") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.softReset #= false
      dut.io.t0.valid #= true
      dut.io.t1.valid #= true
      dut.io.out.ready #= true
      dut.clockDomain.waitSampling()

      // First grant is 0, then rotates to 1
      sleep(1)
      dut.io.out.id.toInt shouldBe 1

      // Assert softReset inside ResetArea while stalling: arbiter state resets back to initial grant 0
      dut.io.out.ready #= false
      dut.io.softReset #= true
      dut.clockDomain.waitSampling()
      dut.io.softReset #= false
      sleep(1)
      dut.io.out.id.toInt shouldBe 0
    }
  }

  // ---------------------------------------------------------------------------
  // CtrlLink.put
  // ---------------------------------------------------------------------------

  "CtrlLink.put" should "gate FlowSink on down.isFiring so stalls and cancels never misfire" in {
    class Dut extends Component {
      val io = new Bundle {
        val up = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
        val doCancel = in Bool ()
        val doHalt = in Bool ()
        val side = master Flow Packet()
      }

      val sink = FlowSink(Packet())
      io.side << sink.flow

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >-> ctrl

        inNode.driveFrom(io.up) { (n, d) => n(dataKey) := d }

        val stage = new ctrl.Area {
          haltWhen(io.doHalt)
          throwWhen(io.doCancel)
          put(sink, this(dataKey) =/= 0) { p =>
            p.id := this(dataKey)(3 downto 0)
            p.data := this(dataKey)
          }
          ctrl.down.driveTo(io.out) { (o, _) => o := this(dataKey) }
        }
      }
      pipe.build()
    }

    simConfig.compile(new Dut).doSim("ctrl_link_flow_sink") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.up.valid #= false
      dut.io.up.payload #= 0
      dut.io.out.ready #= true
      dut.io.doCancel #= false
      dut.io.doHalt #= false
      dut.clockDomain.waitSampling()

      // Push 0x0045 into ctrl stage while stalled by out.ready = false
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0045
      dut.io.out.ready #= false
      dut.clockDomain.waitSampling()
      dut.io.up.valid #= false

      // Stalled by out.ready = false -> must not fire
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Stalled by haltWhen -> must not fire
      dut.io.out.ready #= true
      dut.io.doHalt #= true
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Normal commit -> fires exactly once
      dut.io.doHalt #= false
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe true
      dut.io.side.id.toInt shouldBe 5
      dut.io.side.data.toInt shouldBe 0x0045
      dut.clockDomain.waitSampling()

      // Push 0x0078 and cancel via throwWhen -> must not fire
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0078
      dut.clockDomain.waitSampling()
      dut.io.up.valid #= false
      dut.io.doCancel #= true
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
      dut.io.doCancel #= false

      // Push 0 (cond == false) -> commits downstream without firing sink
      dut.io.up.valid #= true
      dut.io.up.payload #= 0
      dut.clockDomain.waitSampling()
      dut.io.up.valid #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
    }
  }

  it should "propagate backpressure for StreamSink in synchronous = true and false modes" in {
    // 1. synchronous = true with single-caller StreamSink (positional cond argument)
    class SyncDut extends Component {
      val io = new Bundle {
        val up = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
        val side = master Stream Packet()
      }
      val sink = StreamSink(Packet())
      io.side << sink.stream

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >> ctrl
        inNode.driveFrom(io.up) { (n, d) => n(dataKey) := d }

        val stage = new ctrl.Area {
          put(sink, this(dataKey) =/= 0, synchronous = true) { p =>
            p.id := 1
            p.data := this(dataKey)
          }
          ctrl.down.driveTo(io.out) { (o, _) => o := this(dataKey) }
        }
      }
      pipe.build()
    }

    simConfig.compile(new SyncDut).doSim("ctrl_link_stream_sync") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0077
      dut.io.out.ready #= true
      dut.io.side.ready #= false
      sleep(1)
      // Side not ready -> downstream halted, side still valid (ready independent of valid)
      dut.io.out.valid.toBoolean shouldBe false
      dut.io.side.valid.toBoolean shouldBe true
      dut.io.up.ready.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Downstream not ready -> synchronous side must not fire either
      dut.io.out.ready #= false
      dut.io.side.ready #= true
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Both ready -> both fire together
      dut.io.out.ready #= true
      dut.io.side.ready #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.side.valid.toBoolean shouldBe true
      dut.io.side.data.toInt shouldBe 0x0077
      dut.clockDomain.waitSampling()
    }

    // 2. synchronous = false (default) with 2-caller arbitrated StreamSink + enclosing when
    class AsyncDut extends Component {
      val io = new Bundle {
        val up = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
        val contender = slave Stream Packet()
        val side = master Stream Packet()
      }
      val sink = StreamSink(Packet()) // 2 callers: contender (prio 1) + pipeline (prio 0)
      sink.withPriority(1) << io.contender
      io.side << sink.stream

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >> ctrl
        inNode.driveFrom(io.up) { (n, d) => n(dataKey) := d }

        val stage = new ctrl.Area {
          when(this(dataKey) =/= 0) {
            val payloadVal = this(dataKey) + 1
            put(sink) { p => // defaults to cond = True, synchronous = false
              p.id := 2
              p.data := payloadVal
            }
          }
          ctrl.down.driveTo(io.out) { (o, _) => o := this(dataKey) }
        }
      }
      pipe.build()
    }

    simConfig.compile(new AsyncDut).doSim("ctrl_link_stream_async") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0010
      dut.io.out.ready #= false
      dut.io.contender.valid #= true
      dut.io.contender.id #= 0
      dut.io.contender.data #= 0x0099
      dut.io.side.ready #= true

      // Cycle 1: contender wins lowerFirst, pipeline halted
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe true
      dut.io.side.id.toInt shouldBe 0
      dut.io.out.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Cycle 2: contender drops, pipeline side request fires even though out.ready == false
      dut.io.contender.valid #= false
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe true
      dut.io.side.id.toInt shouldBe 2
      dut.io.side.data.toInt shouldBe 0x0011
      dut.clockDomain.waitSampling()

      // Cycle 3: out.ready still false -> fired register prevents side request from firing twice
      sleep(1)
      dut.io.side.valid.toBoolean shouldBe false
      dut.io.out.valid.toBoolean shouldBe true
      dut.clockDomain.waitSampling()

      // Cycle 4: out.ready = true -> pipeline advances cleanly
      dut.io.out.ready #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x0010
      dut.io.side.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
    }
  }

  // ---------------------------------------------------------------------------
  // Cross-FiberPlugin with PluginHierarchy
  // ---------------------------------------------------------------------------

  "FlowSink and StreamSink" should "work across isolated FiberPlugins with withPluginHierarchy()" in {
    class SinkOwnerPlugin extends FiberPlugin {
      val logic = during build new Area {
        val flowSink = FlowSink(Packet())
        val streamSink = StreamSink(Packet()).freeRun()
        val directStreamSink = StreamSink(Packet()).freeRun()

        val flowCount = Reg(UInt(8 bits)) init 0
        val flowSum = Reg(UInt(16 bits)) init 0
        flowSink.onFire { p =>
          flowCount := flowCount + 1
          flowSum := flowSum + p.data
        }

        val streamCount = Reg(UInt(8 bits)) init 0
        val streamSum = Reg(UInt(16 bits)) init 0
        streamSink.onFire { p =>
          streamCount := streamCount + 1
          streamSum := streamSum + p.data
        }

        val directSum = Reg(UInt(16 bits)) init 0
        directStreamSink.onFire { p =>
          directSum := directSum + p.data
        }
      }
    }

    class CallerBPlugin(
        getFlowEn: () => Bool,
        getFlowData: () => UInt,
        getStreamTrig: () => Event,
        getStreamData: () => UInt,
        getDirectIn: () => Stream[Packet]
    ) extends FiberPlugin {
      val logic = during build new Area {
        val owner = host[SinkOwnerPlugin]
        when(getFlowEn()) {
          val localData = getFlowData()
          owner.logic.flowSink.put { p =>
            p.id := 1
            p.data := localData
          }
        }
        owner.logic.streamSink.driveFrom(getStreamTrig()) { p =>
          p.id := 1
          p.data := getStreamData()
        }
        // Single-caller cross-plugin StreamSink via <<
        owner.logic.directStreamSink << getDirectIn()
      }
    }

    class CallerCPlugin(
        getFlowIn: () => Flow[Packet],
        getStreamIn: () => Stream[Packet]
    ) extends FiberPlugin {
      val logic = during build new Area {
        val owner = host[SinkOwnerPlugin]
        // Cross-plugin << on both FlowSink and StreamSink
        owner.logic.flowSink << getFlowIn()
        owner.logic.streamSink << getStreamIn()
      }
    }

    class HierarchyDut extends FiberComponent {
      val io = new Bundle {
        val flowEnB = in Bool ()
        val flowDataB = in UInt (16 bits)
        val flowInC = slave Flow Packet()
        val streamTrigB = slave(Event)
        val streamDataB = in UInt (16 bits)
        val streamInC = slave Stream Packet()
        val directInB = slave Stream Packet()
        val flowCount = out UInt (8 bits)
        val flowSum = out UInt (16 bits)
        val streamCount = out UInt (8 bits)
        val streamSum = out UInt (16 bits)
        val directSum = out UInt (16 bits)
      }

      val owner = new SinkOwnerPlugin
      val callerB = new CallerBPlugin(
        () => io.flowEnB,
        () => io.flowDataB,
        () => io.streamTrigB,
        () => io.streamDataB,
        () => io.directInB
      )
      val callerC = new CallerCPlugin(
        () => io.flowInC,
        () => io.streamInC
      )

      addPlugins(Seq(owner, callerB, callerC))

      Fiber.check {
        io.flowCount := owner.logic.flowCount
        io.flowSum := owner.logic.flowSum
        io.streamCount := owner.logic.streamCount
        io.streamSum := owner.logic.streamSum
        io.directSum := owner.logic.directSum
      }
    }

    // Verify standalone Verilog generation with PluginHierarchy
    SpinalConfig(targetDirectory = "simWorkspace")
      .withPluginHierarchy()
      .generateVerilog(new HierarchyDut)

    simConfig.withPluginHierarchy().compile(new HierarchyDut).doSim("sink_plugin_hierarchy") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.flowEnB #= false
      dut.io.flowDataB #= 0
      dut.io.flowInC.valid #= false
      dut.io.flowInC.id #= 0
      dut.io.flowInC.data #= 0
      dut.io.streamTrigB.valid #= false
      dut.io.streamDataB #= 0
      dut.io.streamInC.valid #= false
      dut.io.streamInC.id #= 0
      dut.io.streamInC.data #= 0
      dut.io.directInB.valid #= false
      dut.io.directInB.id #= 0
      dut.io.directInB.data #= 0
      dut.clockDomain.waitSampling(2)

      // Cross-plugin FlowSink: call from B, then << from C
      dut.io.flowEnB #= true
      dut.io.flowDataB #= 10
      dut.clockDomain.waitSampling()
      dut.io.flowEnB #= false
      dut.io.flowInC.valid #= true
      dut.io.flowInC.id #= 2
      dut.io.flowInC.data #= 25
      dut.clockDomain.waitSampling()
      dut.io.flowInC.valid #= false

      // Simultaneous cross-plugin StreamSink: driveFrom(B) vs <<(C), plus single-caller directInB
      dut.io.streamTrigB.valid #= true
      dut.io.streamDataB #= 100
      dut.io.streamInC.valid #= true
      dut.io.streamInC.id #= 2
      dut.io.streamInC.data #= 200
      dut.io.directInB.valid #= true
      dut.io.directInB.id #= 3
      dut.io.directInB.data #= 42
      sleep(1)
      dut.io.streamTrigB.ready.toBoolean shouldBe true
      dut.io.streamInC.ready.toBoolean shouldBe false
      dut.io.directInB.ready.toBoolean shouldBe true
      dut.clockDomain.waitSampling()

      dut.io.streamTrigB.valid #= false
      dut.io.directInB.valid #= false
      sleep(1)
      dut.io.streamInC.ready.toBoolean shouldBe true
      dut.clockDomain.waitSampling()

      dut.io.streamInC.valid #= false
      dut.clockDomain.waitSampling()

      dut.io.flowCount.toInt shouldBe 2
      dut.io.flowSum.toInt shouldBe 35
      dut.io.streamCount.toInt shouldBe 2
      dut.io.streamSum.toInt shouldBe 300
      dut.io.directSum.toInt shouldBe 42
    }
  }

  // ---------------------------------------------------------------------------
  // Named puts & SinkPut invariants
  // ---------------------------------------------------------------------------

  "SinkPut named puts" should "work across FlowSink, StreamSink, and CtrlLink alongside lambda puts" in {
    class Dut extends Component {
      val io = new Bundle {
        val directEn = in Bool ()
        val condEn = in Bool ()
        val trig = slave(Event)
        val up = slave Stream UInt(16 bits)
        val out = master Stream UInt(16 bits)
        val flowOut = master Flow Packet()
        val streamOut = master Stream Packet()
      }

      val flowSink = FlowSink(Packet())
      val streamSink = StreamSink(Packet())

      when(io.directEn) {
        flowSink(id = U(1, 4 bits), data = U(0x1001, 16 bits))
      }
      flowSink.put(io.condEn)(id = U(2, 4 bits), data = U(0x2002, 16 bits))
      streamSink.driveFrom(io.trig)(id = U(3, 4 bits), data = U(0x3003, 16 bits))

      val pipe = new PipelineArea {
        val dataKey = Payload(UInt(16 bits))
        val inNode = Node()
        val ctrl = CtrlLink()
        inNode >> ctrl
        inNode.driveFrom(io.up) { (n, d) => n(dataKey) := d }

        val stage = new ctrl.Area {
          val v = this(dataKey)
          put(flowSink)(id = U(4, 4 bits), data = v)
          put(streamSink, cond = v =/= 0)(id = U(5, 4 bits), data = v + 1)
          ctrl.down.driveTo(io.out) { (o, _) => o := v }
        }
      }
      pipe.build()

      io.flowOut << flowSink.flow
      io.streamOut << streamSink.stream
    }

    simConfig.compile(new Dut).doSim("sink_named_calls") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.directEn #= false
      dut.io.condEn #= false
      dut.io.trig.valid #= false
      dut.io.up.valid #= false
      dut.io.up.payload #= 0
      dut.io.out.ready #= true
      dut.io.streamOut.ready #= true
      dut.clockDomain.waitSampling()

      // Direct FlowSink named call
      dut.io.directEn #= true
      sleep(1)
      dut.io.flowOut.valid.toBoolean shouldBe true
      dut.io.flowOut.id.toInt shouldBe 1
      dut.io.flowOut.data.toInt shouldBe 0x1001
      dut.clockDomain.waitSampling()
      dut.io.directEn #= false

      // Conditional FlowSink.call(cond)(...) named call + StreamSink.driveFrom named call
      dut.io.condEn #= true
      dut.io.trig.valid #= true
      sleep(1)
      dut.io.flowOut.valid.toBoolean shouldBe true
      dut.io.flowOut.id.toInt shouldBe 2
      dut.io.flowOut.data.toInt shouldBe 0x2002
      dut.io.streamOut.valid.toBoolean shouldBe true
      dut.io.streamOut.id.toInt shouldBe 3
      dut.io.streamOut.data.toInt shouldBe 0x3003
      dut.clockDomain.waitSampling()
      dut.io.condEn #= false
      dut.io.trig.valid #= false

      // CtrlLink.call named calls on both FlowSink and StreamSink
      dut.io.up.valid #= true
      dut.io.up.payload #= 0x0040
      sleep(1)
      dut.io.flowOut.valid.toBoolean shouldBe true
      dut.io.flowOut.id.toInt shouldBe 4
      dut.io.flowOut.data.toInt shouldBe 0x0040
      dut.io.streamOut.valid.toBoolean shouldBe true
      dut.io.streamOut.id.toInt shouldBe 5
      dut.io.streamOut.data.toInt shouldBe 0x0041
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x0040
      dut.clockDomain.waitSampling()
    }
  }

  it should "reject invalid named puts and uninvoked or double-invoked SinkPuts during elaboration" in {
    def elaborate(body: FlowSink[Packet] => Unit): Unit = {
      class Dut extends Component {
        val io = new Bundle {
          val out = master Flow Packet()
        }
        val sink = FlowSink(Packet())
        body(sink)
        io.out << sink.flow
      }
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new Dut)
    }

    // Unknown field
    intercept[Throwable] {
      elaborate(s => s(id = U(0, 4 bits), typo = U(0, 16 bits)))
    }
    // Missing field
    intercept[Throwable] {
      elaborate(s => s(id = U(0, 4 bits)))
    }
    // Duplicate field
    intercept[Throwable] {
      elaborate(s => s(id = U(0, 4 bits), id = U(1, 4 bits), data = U(0, 16 bits)))
    }
    // Type mismatch (Bits assigned to UInt)
    intercept[Throwable] {
      elaborate(s => s(id = B(0, 4 bits), data = U(0, 16 bits)))
    }
    // Uninvoked SinkPut
    intercept[Throwable] {
      elaborate { s =>
        s.put(True)
      }
    }
    // Double-invoked SinkPut
    intercept[Throwable] {
      elaborate { s =>
        val pending = s.put(True)
        pending(id = U(0, 4 bits), data = U(0, 16 bits))
        pending(id = U(1, 4 bits), data = U(1, 16 bits))
      }
    }
  }
}
