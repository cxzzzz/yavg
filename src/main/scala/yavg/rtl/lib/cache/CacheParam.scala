package yavg.rtl.lib.cache

import spinal.core._

case class CacheParam(
    sizeBytes: Int = 4096,
    lineBytes: Int = 32,
    ways: Int = 2,
    mshrCount: Int = 2,
    waitCount: Int = 4,
    replacement: ReplacementPolicyFactory = TreePlruPolicy
) {
  require(sizeBytes > 0 && isPow2(sizeBytes), s"Cache sizeBytes ($sizeBytes) must be a positive power of 2")
  require(lineBytes > 0 && isPow2(lineBytes), s"Cache lineBytes ($lineBytes) must be a positive power of 2")
  require(ways > 0 && isPow2(ways), s"Cache ways ($ways) must be a positive power of 2")
  require(
    sizeBytes >= lineBytes * ways * 2,
    s"Cache requires at least 2 sets (sizeBytes=$sizeBytes, lineBytes=$lineBytes, ways=$ways)"
  )
  require(mshrCount >= 1, s"Cache mshrCount ($mshrCount) must be >= 1")
  require(
    waitCount >= (mshrCount max 2),
    s"Cache waitCount ($waitCount) must be >= max(mshrCount=$mshrCount, 2)"
  )

  def sets: Int = sizeBytes / (lineBytes * ways)
  def lineBits: Int = lineBytes * 8
}

/** Resolved internal geometry and address layout combining `CacheParam` with bus widths. */
private[cache] case class CacheLayout(
    param: CacheParam,
    addrWidth: Int,
    beatBits: Int,
    wordBits: Int
) {
  require(
    wordBits >= 8 && isPow2(wordBits) && beatBits >= wordBits && isPow2(beatBits) && param.lineBits % beatBits == 0,
    s"Invalid cache widths: lineBits=${param.lineBits}, beatBits=$beatBits, wordBits=$wordBits"
  )

  def ways: Int = param.ways
  def sets: Int = param.sets
  def lineBytes: Int = param.lineBytes
  def lineBits: Int = param.lineBits
  def replacement: ReplacementPolicyFactory = param.replacement

  val beatBytes: Int = beatBits / 8
  val wordBytes: Int = wordBits / 8
  val burstLen: Int = lineBits / beatBits
  val wordsPerBeat: Int = beatBits / wordBits

  val wayWidth: Int = log2Up(ways)
  val setWidth: Int = log2Up(sets)
  val offsetWidth: Int = log2Up(lineBytes)
  val beatWidth: Int = log2Up(burstLen)
  val wordWidth: Int = log2Up(wordsPerBeat)
  val byteWidth: Int = log2Up(wordBytes)
  val lineAddrWidth: Int = addrWidth - offsetWidth
  val tagWidth: Int = addrWidth - setWidth - offsetWidth

  require(
    tagWidth > 0,
    s"Cache geometry exceeds addrWidth=$addrWidth (setWidth=$setWidth, offsetWidth=$offsetWidth)"
  )

  case class Addr() extends Bundle {
    val tag = UInt(tagWidth bits)
    val set = UInt(setWidth bits)
    val beat = UInt(beatWidth bits)
    val word = UInt(wordWidth bits)
    val byte = UInt(byteWidth bits)

    def lineAddr: UInt = tag @@ set
  }

  def decodeAddr(address: UInt): Addr = {
    val d = Addr()
    (d.tag, d.set, d.beat, d.word, d.byte) := address
    d
  }
}
