package yavg.rtl.lib.bus.simd

import spinal.core._
import spinal.lib._
import spinal.lib.bus.misc.SizeMapping
import yavg.rtl.lib.bus.CfgPort

/** Bijective word-interleaved address remapper for per-thread local memory on a SimdBus.
  *
  * For each lane address hitting `localMemMap`, swaps thread index bits `[M-1 : K]` with
  * word offset bits `[K-1 : wordShift]` so same-offset accesses across lanes and warps
  * coalesce contiguously without sideband warp/lane IDs.
  */
class SimdBusLocalAddrRemapper(
    val p: SimdBusParameter,
    val localMemMap: SizeMapping,
    val minStrideLog2: Int,
    val maxStrideLog2: Int
) extends Component {
  private val wordShift = p.wordAlignShift
  private val offsetBits = log2Up(localMemMap.size)
  val strideLog2Width: Int = log2Up(maxStrideLog2 + 1)

  require(
    isPow2(localMemMap.size) && (localMemMap.base & (localMemMap.size - 1)) == 0,
    s"localMemMap ($localMemMap) must be power-of-2 sized and aligned"
  )
  require(
    minStrideLog2 >= wordShift && minStrideLog2 <= maxStrideLog2 && maxStrideLog2 < offsetBits,
    s"Invalid strideLog2 range [$minStrideLog2, $maxStrideLog2] for offsetBits=$offsetBits"
  )

  val io = new Bundle {
    val input = slave(SimdBus(p))
    val output = master(SimdBus(p))
    val cfg = slave(CfgPort(UInt(strideLog2Width bits)))
  }

  val activeStrideLog2 = RegInit(U(minStrideLog2, strideLog2Width bits))
  val cfgCmd = io.cfg.cmd.freeRun()
  when(cfgCmd.fire) {
    activeStrideLog2 := cfgCmd.payload
  }
  io.cfg.rsp.valid := RegNext(cfgCmd.fire, False)

  io.output << io.input

  for (i <- 0 until p.laneCount) {
    val laneAddr = io.input.cmd.address(i)
    val basePrefix = UInt(p.addressWidth - offsetBits bits)
    val wordOff = UInt(offsetBits - wordShift bits)
    val byteOff = UInt(wordShift bits)
    (basePrefix, wordOff, byteOff) := laneAddr

    val remappedWordOff = UInt(offsetBits - wordShift bits)
    remappedWordOff := wordOff

    switch(activeStrideLog2) {
      for (k <- minStrideLog2 to maxStrideLog2) {
        is(k) {
          val tid = UInt(offsetBits - k bits)
          val word = UInt(k - wordShift bits)
          (tid, word) := wordOff
          remappedWordOff := word @@ tid
        }
      }
    }

    when(localMemMap.hit(laneAddr)) {
      io.output.cmd.address(i) := basePrefix @@ remappedWordOff @@ byteOff
    }
  }
}
