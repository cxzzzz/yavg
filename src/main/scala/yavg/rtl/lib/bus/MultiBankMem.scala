package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessCapabilities, BmbArbiter, BmbOnChipRam, BmbParameter, BmbSourceParameter}

import scala.collection.mutable

object MultiBankMem {
  def busCapabilities(memSize: BigInt, dataWidth: Int): BmbAccessCapabilities =
    BmbOnChipRam.busCapabilities(size = memSize, dataWidth = dataWidth)
}

/** Word-interleaved multi-bank shared memory backed by standard BmbOnChipRam banks. */
class MultiBankMem(
    val memSize: BigInt,
    val bankNum: Int,
    val portNum: Int,
    val busParam: BmbParameter
) extends Component {
  private val wordAlignShift = busParam.access.wordRangeLength
  private val bankIdxWidth = log2Up(bankNum)
  private val bankSize = memSize / bankNum
  private val bankAddrWidth = log2Up(bankSize)

  require(isPow2(memSize) && log2Up(memSize) == busParam.access.addressWidth)
  require(isPow2(bankNum) && bankNum >= 1 && bankSize >= busParam.access.byteCount)
  require(portNum >= 1)
  require(busParam.access.canRead && busParam.access.canWrite && busParam.access.canMask)
  require(!busParam.access.allowBurst, "MultiBankMem only supports single-beat accesses")
  // Round-robin bank response arbitration preserves BMB same-source ordering only when either
  // single-banked or each source has at most one transaction in flight.
  require(
    bankNum == 1 || busParam.access.sources.values.forall(_.maximumPendingTransaction == 1),
    "Multi-bank MultiBankMem requires maximumPendingTransaction == 1 per source"
  )

  val io = new Bundle {
    val bus = Vec.fill(portNum)(slave(Bmb(busParam)))
  }

  private val bankInputParam = busParam.copy(
    access = busParam.access.copy(addressWidth = bankAddrWidth)
  )

  private val portIdxWidth = log2Up(portNum)
  private val bankOutputSources = mutable.LinkedHashMap[Int, BmbSourceParameter]()
  for (pIdx <- 0 until portNum; (srcId, srcParam) <- bankInputParam.access.sources) {
    bankOutputSources((srcId << portIdxWidth) | pIdx) = srcParam
  }
  private val bankOutputParam = bankInputParam.copy(
    access = bankInputParam.access.copy(sources = bankOutputSources)
  )

  val banks = Seq.fill(bankNum) {
    new BmbOnChipRam(p = bankOutputParam, size = bankSize)
  }

  private val bankArbiters = Seq.tabulate(bankNum) { b =>
    val arb = new BmbArbiter(
      inputsParameter = Seq.fill(portNum)(bankInputParam),
      outputParameter = bankOutputParam,
      lowerFirstPriority = false
    )
    arb.io.output >> banks(b).io.bus
    arb
  }

  val portLogics = for (p <- 0 until portNum) yield new Area {
    val cmd = io.bus(p).cmd
    val rowIdx = UInt(bankAddrWidth - wordAlignShift bits)
    val bankIdx = UInt(bankIdxWidth bits)
    val byteOff = UInt(wordAlignShift bits)
    (rowIdx, bankIdx, byteOff) := cmd.address

    when(cmd.valid) {
      assert(byteOff === 0, "MultiBankMem requires word-aligned accesses")
      assert(cmd.last, "MultiBankMem only supports single-beat accesses")
    }

    val demuxedCmds = StreamDemux(cmd, bankIdx, bankNum)
    for (b <- 0 until bankNum) {
      bankArbiters(b).io.inputs(p).cmd.translateFrom(demuxedCmds(b)) { (dst, src) =>
        dst.fragment.weakAssignFrom(src.fragment)
        dst.last := src.last
        dst.fragment.address.removeAssignments() := rowIdx @@ byteOff
      }
    }

    val bankRsps = bankArbiters.map(_.io.inputs(p).rsp)
    io.bus(p).rsp << StreamArbiterFactory().roundRobin.on(bankRsps)
  }
}
