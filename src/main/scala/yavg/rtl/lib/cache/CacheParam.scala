package yavg.rtl.lib.cache

import spinal.core._

case class CacheParam(
    sizeBytes: Int = 4096,
    lineBytes: Int = 32,
    ways: Int = 2,
    replacement: ReplacementPolicyFactory = TreePlruPolicy
) {
  require(sizeBytes > 0 && isPow2(sizeBytes), s"Cache sizeBytes ($sizeBytes) must be a positive power of 2")
  require(lineBytes > 0 && isPow2(lineBytes), s"Cache lineBytes ($lineBytes) must be a positive power of 2")
  require(ways > 0 && isPow2(ways), s"Cache ways ($ways) must be a positive power of 2")
  require(
    sizeBytes >= lineBytes * ways * 2,
    s"Cache requires at least 2 sets (sizeBytes=$sizeBytes, lineBytes=$lineBytes, ways=$ways)"
  )

  def sets: Int = sizeBytes / (lineBytes * ways)
  def lineBits: Int = lineBytes * 8

  def wayWidth: Int = log2Up(ways)
  def setWidth: Int = log2Up(sets)
  def offsetWidth: Int = log2Up(lineBytes)

  def tagWidth(addrWidth: Int): Int = {
    val w = addrWidth - setWidth - offsetWidth
    require(
      w > 0,
      s"Cache geometry exceeds addrWidth=$addrWidth (setWidth=$setWidth, offsetWidth=$offsetWidth)"
    )
    w
  }

  def lineAddrWidth(addrWidth: Int): Int = addrWidth - offsetWidth

  case class Addr(addrWidth: Int) extends Bundle {
    val tag = UInt(tagWidth(addrWidth) bits)
    val set = UInt(setWidth bits)
    val offset = UInt(offsetWidth bits)

    def lineAddr: UInt = tag @@ set
  }

  def decodeAddr(addr: UInt): Addr = {
    val d = Addr(addr.getWidth)
    (d.tag, d.set, d.offset) := addr
    d
  }
}
