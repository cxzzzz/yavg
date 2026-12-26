package yavg.lib

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import spinal.core._
import spinal.core.fiber.Fiber
import spinal.core.sim._
import spinal.lib._
import spinal.lib.fsm._

import yavg.rtl.lib.{CtrlArea, CtrlState, FlowSink, StreamSink}
import yavg.rtl.lib.plugin.{FiberComponent, FiberPlugin}
import yavg.rtl.lib.plugin.PluginHierarchy._

class CtrlBlockCases extends AnyFlatSpec with Matchers {

  private case class Packet() extends Bundle {
    val id = UInt(4 bits)
    val data = UInt(16 bits)
  }

  private def simConfig = SimConfig

  "CtrlArea" should "perform exclude-self synchronous get/put handshakes and conditional Flow emits" in {
    class Dut extends Component {
      val io = new Bundle {
        val inA = slave Stream UInt(16 bits)
        val inB = slave Stream UInt(4 bits)
        val hold = in Bool ()
        val out = master Stream Packet()
        val tag = master Flow UInt(4 bits)
        val fireCount = spinal.core.out(UInt(8 bits))
      }

      val count = Reg(UInt(8 bits)) init 0

      val worker = new CtrlArea {
        val data = get(io.inA)
        val id = get(io.inB)

        haltWhen(io.hold)

        io.tag.setIdle()
        put(io.out, synchronous = true)(id = id, data = data)
        when(id =/= 0) {
          put(io.tag)(_ := id)
        }

        when(isFiring) {
          count := count + 1
        }
      }

      io.fireCount := count
    }

    simConfig.compile(new Dut).doSim("ctrl_area_sync_handshake") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.inA.valid #= false
      dut.io.inA.payload #= 0x1234
      dut.io.inB.valid #= false
      dut.io.inB.payload #= 5
      dut.io.hold #= false
      dut.io.out.ready #= false
      dut.clockDomain.waitSampling()

      // Only inA valid -> out.valid stays false, inB.ready true (inA valid & out not ready -> wait: inB.ready needs out.ready)
      dut.io.inA.valid #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe false
      dut.io.inA.ready.toBoolean shouldBe false

      // Both inputs valid, out.ready == false -> exclude-self drives out.valid == true without depending on out.ready
      dut.io.inB.valid #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 5
      dut.io.out.data.toInt shouldBe 0x1234
      dut.io.inA.ready.toBoolean shouldBe false
      dut.io.inB.ready.toBoolean shouldBe false
      dut.io.tag.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
      dut.io.fireCount.toInt shouldBe 0

      // Hold asserted while out.ready == true -> blocks everything
      dut.io.out.ready #= true
      dut.io.hold #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe false
      dut.io.inA.ready.toBoolean shouldBe false
      dut.io.inB.ready.toBoolean shouldBe false
      dut.io.tag.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
      dut.io.fireCount.toInt shouldBe 0

      // Release hold -> fires atomically (out + tag + count)
      dut.io.hold #= false
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.inA.ready.toBoolean shouldBe true
      dut.io.inB.ready.toBoolean shouldBe true
      dut.io.tag.valid.toBoolean shouldBe true
      dut.io.tag.payload.toInt shouldBe 5
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.fireCount.toInt shouldBe 1

      // id == 0 -> fires out without firing conditional Flow tag
      dut.io.inB.payload #= 0
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.tag.valid.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.fireCount.toInt shouldBe 2
    }
  }

  it should "support FlowSink/StreamSink get & put symmetry and conditional get inside when" in {
    class Dut extends Component {
      val io = new Bundle {
        val inFlow = slave Flow Packet()
        val aux = slave Stream UInt(16 bits)
        val out = master Stream Packet()
        val observedFire = spinal.core.out(Bool())
      }

      val inSink = FlowSink(Packet())
      val outSink = StreamSink(Packet())
      inSink << io.inFlow
      io.out << outSink.stream

      val step = new CtrlArea {
        val pkt = get(inSink)
        val needAux = pkt.id =/= 0
        val delta = UInt(16 bits)
        delta := 0
        when(needAux) {
          delta := get(io.aux)
        }
        put(outSink, synchronous = true)(id = pkt.id, data = pkt.data + delta)
      }

      io.observedFire := step.isFiring
    }

    simConfig.compile(new Dut).doSim("ctrl_area_sink_and_cond_get") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.inFlow.valid #= false
      dut.io.inFlow.id #= 0
      dut.io.inFlow.data #= 0
      dut.io.aux.valid #= false
      dut.io.aux.payload #= 0x0010
      dut.io.out.ready #= true
      dut.clockDomain.waitSampling()

      // id == 0 -> aux is NOT consumed (aux.ready == false) and fires immediately
      dut.io.inFlow.valid #= true
      dut.io.inFlow.id #= 0
      dut.io.inFlow.data #= 0x0100
      sleep(1)
      dut.io.aux.ready.toBoolean shouldBe false
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.data.toInt shouldBe 0x0100
      dut.io.observedFire.toBoolean shouldBe true
      dut.clockDomain.waitSampling()

      // id == 3 with aux valid -> consumes aux and adds delta
      dut.io.inFlow.id #= 3
      dut.io.inFlow.data #= 0x0200
      dut.io.aux.valid #= true
      dut.io.aux.payload #= 0x0005
      sleep(1)
      dut.io.aux.ready.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      dut.io.out.data.toInt shouldBe 0x0205
      dut.clockDomain.waitSampling()
    }
  }

  it should "trip hardware assertion when get(Flow) is dropped due to backpressure" in {
    class Dut extends Component {
      val io = new Bundle {
        val inFlow = slave Flow UInt(16 bits)
        val out = master Stream UInt(16 bits)
      }

      val area = new CtrlArea {
        val v = get(io.inFlow)
        put(io.out, synchronous = true)(_ := v)
      }
    }

    val compiled = simConfig.compile(new Dut)
    intercept[Throwable] {
      compiled.doSim("ctrl_area_flow_drop_assert") { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.inFlow.valid #= true
        dut.io.inFlow.payload #= 0x42
        dut.io.out.ready #= false
        dut.clockDomain.waitSampling(2)
      }
    }
  }

  it should "split multi-output asynchronous puts cleanly without double-firing" in {
    class Dut extends Component {
      val io = new Bundle {
        val in = slave Stream UInt(16 bits)
        val outA = master Stream Packet()
        val outB = master Stream Packet()
      }

      val sinkA = StreamSink(Packet())
      val sinkB = StreamSink(Packet())
      io.outA << sinkA.stream
      io.outB << sinkB.stream

      val fanout = new CtrlArea {
        val v = get(io.in)
        put(sinkA)(id = U(1, 4 bits), data = v)
        put(sinkB)(id = U(2, 4 bits), data = v + 1)
      }
    }

    simConfig.compile(new Dut).doSim("ctrl_area_multi_async_put") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.in.valid #= true
      dut.io.in.payload #= 0x0050
      dut.io.outA.ready #= true
      dut.io.outB.ready #= false
      dut.clockDomain.waitSampling()

      // Cycle 1: outA fired, outB stalled -> in must not have been consumed yet
      sleep(1)
      dut.io.outA.valid.toBoolean shouldBe false // fired latch prevents double-firing outA
      dut.io.outB.valid.toBoolean shouldBe true
      dut.io.outB.data.toInt shouldBe 0x0051
      dut.io.in.ready.toBoolean shouldBe false
      dut.clockDomain.waitSampling()

      // Cycle 2: release outB -> outB fires and in is consumed atomically
      dut.io.outB.ready #= true
      sleep(1)
      dut.io.outA.valid.toBoolean shouldBe false
      dut.io.outB.valid.toBoolean shouldBe true
      dut.io.in.ready.toBoolean shouldBe true
      dut.clockDomain.waitSampling()

      // Next transaction sees both outputs active again
      dut.io.in.payload #= 0x0060
      sleep(1)
      dut.io.outA.valid.toBoolean shouldBe true
      dut.io.outA.data.toInt shouldBe 0x0060
      dut.io.outB.valid.toBoolean shouldBe true
      dut.io.outB.data.toInt shouldBe 0x0061
      dut.clockDomain.waitSampling()
    }
  }

  it should "work inside FiberPlugin with withPluginHierarchy() and expose isFiring to sibling CtrlAreas" in {
    class WorkerPlugin(
        getIn: () => Stream[UInt],
        getOut: () => Stream[Packet],
        getBothFired: () => Bool
    ) extends FiberPlugin {
      val logic = during build new Area {
        val mid = StreamSink(Packet())
        val both = RegInit(False)

        val prod = new CtrlArea {
          val v = get(getIn())
          put(mid, synchronous = true)(id = v(3 downto 0), data = v)
        }

        val cons = new CtrlArea {
          val pkt = get(mid)
          put(getOut(), synchronous = true)(id = pkt.id, data = pkt.data + 1)
          when(isFiring) {
            both := prod.isFiring
          }
        }

        getBothFired() := both
      }
    }

    class HierarchyDut extends FiberComponent {
      val io = new Bundle {
        val in = slave Stream UInt(16 bits)
        val out = master Stream Packet()
        val bothFired = spinal.core.out(Bool())
      }
      addPlugins(Seq(new WorkerPlugin(() => io.in, () => io.out, () => io.bothFired)))
    }

    SpinalConfig(targetDirectory = "simWorkspace")
      .withPluginHierarchy()
      .generateVerilog(new HierarchyDut)

    simConfig.withPluginHierarchy().compile(new HierarchyDut).doSim("ctrl_area_plugin_hierarchy") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.in.valid #= true
      dut.io.in.payload #= 0x00a3
      dut.io.out.ready #= true
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.id.toInt shouldBe 3
      dut.io.out.data.toInt shouldBe 0x00a4
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.bothFired.toBoolean shouldBe true
    }
  }

  "CtrlState" should "silence inactive states, coordinate async multi-put and sync get/put, and reset across cycles" in {
    class Dut extends Component {
      val io = new Bundle {
        val in = slave Stream UInt(16 bits)
        val evts = Vec(master(Event), 2)
        val out = master Stream UInt(16 bits)
        val busy = spinal.core.out(Bool())
      }

      val fsm = new StateMachine {
        val idle: State = makeInstantEntry()
        val prep: State = new CtrlState {
          io.evts.foreach(put(_)(_ => ()))
          whenCompleted { goto(send) }
        }
        val send: State = new CtrlState {
          val v = get(io.in)
          put(io.out, synchronous = true)(_ := v + 1)
          whenCompleted { goto(idle) }
        }

        idle.whenIsActive {
          when(io.in.valid) { goto(prep) }
        }
      }

      io.busy := !fsm.isActive(fsm.idle)
    }

    simConfig.compile(new Dut).doSim("ctrl_state_fsm") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.in.valid #= false
      dut.io.in.payload #= 0
      dut.io.evts(0).ready #= false
      dut.io.evts(1).ready #= false
      dut.io.out.ready #= false
      dut.clockDomain.waitSampling()

      // IDLE: inactive CtrlStates must keep all outputs silent and input blocked
      sleep(1)
      dut.io.busy.toBoolean shouldBe false
      dut.io.in.ready.toBoolean shouldBe false
      dut.io.evts(0).valid.toBoolean shouldBe false
      dut.io.evts(1).valid.toBoolean shouldBe false
      dut.io.out.valid.toBoolean shouldBe false

      // Trigger first transaction -> IDLE -> PREP
      dut.io.in.valid #= true
      dut.io.in.payload #= 0x0010
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.busy.toBoolean shouldBe true
      dut.io.in.ready.toBoolean shouldBe false
      dut.io.evts(0).valid.toBoolean shouldBe true
      dut.io.evts(1).valid.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe false

      // Complete evts(0) only; evts(0).valid must drop while evts(1) stays valid
      dut.io.evts(0).ready #= true
      dut.clockDomain.waitSampling()
      dut.io.evts(0).ready #= false
      sleep(1)
      dut.io.evts(0).valid.toBoolean shouldBe false
      dut.io.evts(1).valid.toBoolean shouldBe true
      dut.io.out.valid.toBoolean shouldBe false

      // Complete evts(1) -> PREP -> SEND
      dut.io.evts(1).ready #= true
      dut.clockDomain.waitSampling()
      dut.io.evts(1).ready #= false
      sleep(1)
      dut.io.evts(0).valid.toBoolean shouldBe false
      dut.io.evts(1).valid.toBoolean shouldBe false
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x0011
      dut.io.in.ready.toBoolean shouldBe false

      // Complete SEND -> IDLE
      dut.io.out.ready #= true
      sleep(1)
      dut.io.in.ready.toBoolean shouldBe true
      dut.clockDomain.waitSampling()
      dut.io.in.valid #= false
      dut.io.out.ready #= false
      sleep(1)
      dut.io.busy.toBoolean shouldBe false

      // Second transaction verifies async fired flags cleared cleanly
      dut.io.in.valid #= true
      dut.io.in.payload #= 0x0020
      dut.clockDomain.waitSampling()
      sleep(1)
      dut.io.evts(0).valid.toBoolean shouldBe true
      dut.io.evts(1).valid.toBoolean shouldBe true
      dut.io.evts(0).ready #= true
      dut.io.evts(1).ready #= true
      dut.clockDomain.waitSampling()
      dut.io.evts(0).ready #= false
      dut.io.evts(1).ready #= false
      dut.io.out.ready #= true
      sleep(1)
      dut.io.out.valid.toBoolean shouldBe true
      dut.io.out.payload.toInt shouldBe 0x0021
      dut.clockDomain.waitSampling()
    }
  }
}
