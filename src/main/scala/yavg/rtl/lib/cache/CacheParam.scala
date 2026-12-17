package yavg.rtl.lib.cache

import spinal.core.{isPow2, log2Up}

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

  def setCount: Int = sizeBytes / (lineBytes * ways)
  def lineOffsetWidth: Int = log2Up(lineBytes)
  def indexWidth: Int = log2Up(setCount)
  def wayWidth: Int = log2Up(ways)
}
