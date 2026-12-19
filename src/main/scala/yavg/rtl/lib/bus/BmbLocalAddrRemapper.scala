package yavg.rtl.lib.bus

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb._
import spinal.lib.bus.misc.SizeMapping

/** Bijective word-interleaved address remapper for per-thread local memory.
  *
  * For addresses hitting `localMemMap`, swaps thread index bits `[M-1 : K]` with
  * word offset bits `[K-1 : wordShift]` so same-offset accesses across lanes and warps
  * coalesce contiguously and spread across cache sets without sideband warp/lane IDs.
  */
class BmbLocalAddrRemapper(
    val p: BmbParameter,
    val localMemMap: SizeMapping,
    val minStrideLog2: Int,
    val maxStrideLog2: Int
) extends Component {
  private val wordShift = p.access.wordRangeLength
  private val offsetBits = log2Up(localMemMap.size)
  val strideLog2Width: Int = log2Up(maxStrideLog2 + 1)

  require(
    p.access.lengthWidth <= wordShift && p.access.alignment != BmbParameter.BurstAlignement.BYTE,
    "BmbLocalAddrRemapper requires single-beat word-aligned BMB"
  )
  require(
    isPow2(localMemMap.size) && (localMemMap.base & (localMemMap.size - 1)) == 0,
    s"localMemMap ($localMemMap) must be power-of-2 sized and aligned"
  )
  require(
    minStrideLog2 >= wordShift && minStrideLog2 <= maxStrideLog2 && maxStrideLog2 < offsetBits,
    s"Invalid strideLog2 range [$minStrideLog2, $maxStrideLog2] for offsetBits=$offsetBits"
  )

  val io = new Bundle {
    val input = slave(Bmb(p))
    val output = master(Bmb(p))
    val cfg = slave(CfgPort(UInt(strideLog2Width bits)))
  }

  val activeStrideLog2 = RegInit(U(minStrideLog2, strideLog2Width bits))
  io.cfg.cmd.ready := True
  when(io.cfg.cmd.fire) {
    activeStrideLog2 := io.cfg.cmd.payload
  }
  io.cfg.rsp.valid := RegNext(io.cfg.cmd.fire, False)

  io.output << io.input

  val basePrefix = UInt(p.access.addressWidth - offsetBits bits)
  val wordOff = UInt(offsetBits - wordShift bits)
  val byteOff = UInt(wordShift bits)
  (basePrefix, wordOff, byteOff) := io.input.cmd.address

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

  when(localMemMap.hit(io.input.cmd.address)) {
    io.output.cmd.address := basePrefix @@ remappedWordOff @@ byteOff
  }
}
