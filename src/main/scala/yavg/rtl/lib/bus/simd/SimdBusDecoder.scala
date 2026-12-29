package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.bus.misc.{AddressMapping, DefaultMapping}
import spinal.lib.misc.pipeline.{Node, Payload}
import yavg.rtl.lib.pipeline.{CtrlLink, PipelineArea}

/** Routes a SimdBus to multiple address-space outputs.
  *
  * Uses an asynchronous `ForkL(false)` so single-space requests forward with zero extra latency
  * and mixed-space requests dispatch concurrently to all targeted output ports without
  * cross-space head-of-line blocking.
  */
class SimdBusDecoder(
    val p: SimdBusParameter,
    val mappings: Seq[AddressMapping]
) extends Component {
  require(mappings.nonEmpty)
  require(
    mappings.count(_ == DefaultMapping) <= 1,
    "SimdBusDecoder supports at most one DefaultMapping"
  )
  require(
    !AddressMapping.verifyOverlapping(mappings),
    s"SimdBusDecoder explicit mappings overlap: $mappings"
  )

  val io = new Bundle {
    val input = slave(SimdBus(p))
    val outputs = Vec.fill(mappings.size)(master(SimdBus(p)))
  }

  private val cmdArea = new PipelineArea {
    val inNode, forkNode = Node()
    val outCtrls = Seq.fill(mappings.size)(CtrlLink())
    inNode >-> forkNode >> ForkL(synchronous = false) >> outCtrls

    val inCmd = Payload(SimdBusCmd(p))
    val hitMask = Seq.fill(mappings.size)(Payload(Bits(p.laneCount bits)))

    inNode.driveFrom(io.input.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    val decode = new inNode.Area {
      val cmd = this(inCmd)

      when(isValid) {
        assert(cmd.laneMask.orR, "SimdBusDecoder received empty laneMask")
      }

      val explicitHits = mappings.map {
        case DefaultMapping => B(0, p.laneCount bits)
        case mapping =>
          Vec.tabulate(p.laneCount)(i => mapping.hit(cmd.address(i))).asBits
      }
      val anyExplicitHit = explicitHits.reduce(_ | _)

      val hitMasks = Vec.tabulate(mappings.size) { m =>
        val rawHit = if (mappings(m) == DefaultMapping) ~anyExplicitHit else explicitHits(m)
        cmd.laneMask & rawHit
      }

      for (m <- mappings.indices) {
        this(hitMask(m)) := hitMasks(m)
      }

      when(isValid) {
        assert(
          hitMasks.reduce(_ | _) === cmd.laneMask,
          "SimdBusDecoder received lane address matching no output mapping"
        )
      }
    }

    for (m <- mappings.indices) {
      val ctrl = outCtrls(m)
      new ctrl.Area {
        val active = this(hitMask(m)).orR
        terminateWhen(!active)
        ignoreReadyWhen(!active)

        down.driveTo(io.outputs(m).cmd) { (dst, node) =>
          dst := node(inCmd)
          dst.laneMask.allowOverride := node(hitMask(m))
        }
      }
    }

    build()
  }

  private val rspArea = new Area {
    io.input.rsp << StreamArbiterFactory().roundRobin.on(io.outputs.map(_.rsp)).m2sPipe()
  }
}
