package yavg.lib

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import spinal.core._
import spinal.core.sim._
import spinal.lib._

import yavg.rtl.lib.BundleAssign._

class BundleAssignCases extends AnyFlatSpec with Matchers {

  private def simConfig = SimConfig.withConfig(SpinalConfig(targetDirectory = "simWorkspace"))

  case class Sample() extends Bundle {
    val a = UInt(8 bits)
    val b = Bits(16 bits)
    val flag = Bool()
  }

  "BundleAssign" should "support full assign, expression chaining, and partial assignSome" in {
    class Dut extends Component {
      val io = new Bundle {
        val in = slave Stream Sample()
        val outFull = master Stream Sample()
        val outPartial = master Flow Sample()
      }

      io.outFull << io.in.translateWith(
        Sample().assign(a = io.in.a + 1, b = ~io.in.b, flag = !io.in.flag)
      )

      io.outPartial.valid := io.in.valid
      io.outPartial.payload.a := 0x55
      io.outPartial.payload.assignSome(b = io.in.b, flag = io.in.flag)
    }

    simConfig.compile(new Dut).doSim("bundle_assign_basic") { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.in.valid #= true
      dut.io.in.a #= 0x10
      dut.io.in.b #= 0x0f0f
      dut.io.in.flag #= false
      dut.io.outFull.ready #= true

      sleep(1)
      dut.io.outFull.valid.toBoolean shouldBe true
      dut.io.outFull.a.toInt shouldBe 0x11
      dut.io.outFull.b.toInt shouldBe 0xf0f0
      dut.io.outFull.flag.toBoolean shouldBe true

      dut.io.outPartial.valid.toBoolean shouldBe true
      dut.io.outPartial.a.toInt shouldBe 0x55
      dut.io.outPartial.b.toInt shouldBe 0x0f0f
      dut.io.outPartial.flag.toBoolean shouldBe false
      dut.clockDomain.waitSampling()
    }
  }

  it should "reject unknown, duplicate, missing, or type-mismatched fields during elaboration" in {
    def elaborate(body: Sample => Unit): Unit = {
      class Dut extends Component {
        val result = out(Sample())
        body(result)
      }
      SpinalConfig(targetDirectory = "simWorkspace").generateVerilog(new Dut)
    }

    // Unknown field
    intercept[Throwable] {
      elaborate(_.assign(a = U(0, 8 bits), b = B(0, 16 bits), typo = False))
    }
    // Missing field in strict assign
    intercept[Throwable] {
      elaborate(_.assign(a = U(0, 8 bits), b = B(0, 16 bits)))
    }
    // Duplicate field in assignSome
    intercept[Throwable] {
      elaborate(_.assignSome(a = U(0, 8 bits), a = U(1, 8 bits)))
    }
    // Type mismatch
    intercept[Throwable] {
      elaborate(_.assign(a = B(0, 8 bits), b = B(0, 16 bits), flag = False))
    }
  }
}
