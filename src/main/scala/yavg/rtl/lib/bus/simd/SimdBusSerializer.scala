package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.misc.pipeline.{Builder, Payload}
import yavg.rtl.lib.pipeline.CtrlLink

/** Serializes a SimdBus into single-beat scalar BMB transactions (e.g. for MMIO / control regs).
  *
  * Packs `(origContext, laneIdx)` into BMB context so responses require zero internal slot storage.
  */
class SimdBusSerializer(
    val inParam: SimdBusParameter,
    val maxPendingPerSource: Int = 32
) extends Component {
  private val laneIdxWidth = log2Up(inParam.laneCount)

  val outParam: BmbParameter = BmbAccessParameter(inParam.addressWidth, inParam.dataWidth)
    .addSources(
      inParam.sourceCount,
      BmbSourceParameter(
        contextWidth = inParam.contextWidth + laneIdxWidth,
        lengthWidth = inParam.wordAlignShift,
        maximumPendingTransaction = maxPendingPerSource
      )
    )
    .toBmbParameter()

  val io = new Bundle {
    val input = slave(SimdBus(inParam))
    val output = master(Bmb(outParam))
  }

  private val cmdArea = new Area {
    val serCtrl = CtrlLink()
    val inCmd = Payload(SimdBusCmd(inParam))
    val remainingMask = Reg(Bits(inParam.laneCount bits)) init 0

    serCtrl.up.driveFrom(io.input.cmd) { (node, cmd) =>
      node(inCmd) := cmd
    }

    val serialize = new serCtrl.Area {
      val cmd = this(inCmd)
      val activeMask = Mux(remainingMask === 0, cmd.laneMask, remainingMask)

      when(isValid) {
        assert(cmd.laneMask.orR, "SimdBusSerializer received empty laneMask")
      }

      val selOh = OHMasking.first(activeMask)
      val selIdx = OHToUInt(selOh)
      val nextRemaining = activeMask & ~selOh

      down.driveTo(io.output.cmd) { (bmbCmd, _) =>
        when(cmd.isWrite) { bmbCmd.setWrite() } otherwise { bmbCmd.setRead() }
        bmbCmd.address := MuxOH(selOh, cmd.address)
        bmbCmd.length := inParam.byteCount - 1
        bmbCmd.data := MuxOH(selOh, cmd.data)
        bmbCmd.mask := MuxOH(selOh, cmd.mask)
        bmbCmd.source := cmd.source
        bmbCmd.context := cmd.context ## selIdx.asBits
        bmbCmd.last := True
      }

      duplicateWhen(nextRemaining.orR)

      when(down.isFiring) {
        remainingMask := nextRemaining
      }
    }

    Builder(serCtrl)
  }

  private val rspArea = new Area {
    io.input.rsp.translateFrom(io.output.rsp) { (dst, src) =>
      val origCtx = Bits(inParam.contextWidth bits)
      val laneIdx = UInt(laneIdxWidth bits)
      (origCtx, laneIdx) := src.context

      dst.source := src.source
      dst.context := origCtx
      dst.laneMask := UIntToOh(laneIdx, inParam.laneCount)
      dst.data.foreach(_ := src.data)
    }

    when(io.output.rsp.fire) {
      assert(io.output.rsp.isSuccess, "SimdBusSerializer received BMB error response")
    }
  }
}
