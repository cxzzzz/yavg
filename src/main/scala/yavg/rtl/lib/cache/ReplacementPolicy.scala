package yavg.rtl.lib.cache

import spinal.core._

trait ReplacementPolicy {
  def selectVictim(setIdx: UInt): UInt
  def recordHit(setIdx: UInt, way: UInt): Unit
  def recordFill(setIdx: UInt, way: UInt): Unit
  def clear(): Unit = {}
}

trait ReplacementPolicyFactory {
  def build(setCount: Int, ways: Int): ReplacementPolicy
}

private[cache] object SingleWayPolicy extends ReplacementPolicy {
  override def selectVictim(setIdx: UInt): UInt = U(0, 0 bits)
  override def recordHit(setIdx: UInt, way: UInt): Unit = {}
  override def recordFill(setIdx: UInt, way: UInt): Unit = {}
}

case object TreePlruPolicy extends ReplacementPolicyFactory {
  override def build(setCount: Int, ways: Int): ReplacementPolicy = {
    require(setCount > 0, s"TreePlruPolicy setCount ($setCount) must be positive")
    require(ways > 0 && isPow2(ways), s"TreePlruPolicy ways ($ways) must be a positive power of 2")
    if (ways == 1) SingleWayPolicy
    else
      new Area with ReplacementPolicy {
        private val depth = log2Up(ways)
        private val states = Vec.fill(setCount)(Reg(Bits(ways - 1 bits)) init 0)

        override def selectVictim(setIdx: UInt): UInt = {
          val bits = states(setIdx)
          def walk(node: Int, level: Int): Bits = {
            val dir = bits(node)
            if (level == depth - 1) dir.asBits
            else dir ## Mux(dir, walk(2 * node + 2, level + 1), walk(2 * node + 1, level + 1))
          }
          walk(0, 0).asUInt
        }

        private def touch(setIdx: UInt, way: UInt): Unit = {
          val cur = states(setIdx)
          val next = Bits(ways - 1 bits)
          def update(node: Int, level: Int, onPath: Bool): Unit = {
            val goRight = way(depth - 1 - level)
            next(node) := Mux(onPath, !goRight, cur(node))
            if (level < depth - 1) {
              update(2 * node + 1, level + 1, onPath && !goRight)
              update(2 * node + 2, level + 1, onPath && goRight)
            }
          }
          update(0, 0, True)
          states(setIdx) := next
        }

        override def recordHit(setIdx: UInt, way: UInt): Unit = touch(setIdx, way)
        override def recordFill(setIdx: UInt, way: UInt): Unit = touch(setIdx, way)
        override def clear(): Unit = states.foreach(_ := 0)
      }
  }
}
