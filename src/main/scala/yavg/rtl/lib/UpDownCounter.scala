package yavg.rtl.lib

import spinal.core._

class UpDownCounter(
    val maxValue: Int,
    val initValue: Int = 0,
    val maxStep: Int = 1,
    val checkOverflow: Boolean = true,
    val checkUnderflow: Boolean = true
) extends ImplicitArea[UInt] {
  require(maxValue >= 1, s"UpDownCounter maxValue must be >= 1, got $maxValue")
  require(
    maxStep >= 1 && maxStep <= maxValue,
    s"UpDownCounter maxStep ($maxStep) must be in [1, $maxValue]"
  )
  require(
    initValue >= 0 && initValue <= maxValue,
    s"UpDownCounter initValue ($initValue) must be in [0, $maxValue]"
  )

  val width: Int = log2Up(maxValue + 1)
  val stepWidth: Int = log2Up(maxStep + 1)
  val value: UInt = Reg(UInt(width bits)) init initValue

  val incAmount: UInt = U(0, stepWidth bits).allowOverride
  val decAmount: UInt = U(0, stepWidth bits).allowOverride

  def increment(delta: UInt = U(1)): Unit = {
    require(
      delta.getWidth <= stepWidth,
      s"UpDownCounter inc delta width (${delta.getWidth}) exceeds stepWidth ($stepWidth)"
    )
    incAmount := delta.resized
  }

  def decrement(delta: UInt = U(1)): Unit = {
    require(
      delta.getWidth <= stepWidth,
      s"UpDownCounter dec delta width (${delta.getWidth}) exceeds stepWidth ($stepWidth)"
    )
    decAmount := delta.resized
  }

  val isEmpty: Bool = value === 0
  val isFull: Bool = value === maxValue
  val canIncrementMax: Bool = value <= (maxValue - maxStep)

  def canIncrement(delta: Int): Bool = {
    require(delta >= 0 && delta <= maxValue, s"UpDownCounter canIncrement delta ($delta) must be in [0, $maxValue]")
    value <= (maxValue - delta)
  }

  def canIncrement(delta: UInt): Bool =
    (value +^ delta.resize(width)) <= maxValue

  // Evaluate in (width + 1) bits so simultaneous inc/dec never wraps before subtraction.
  private val sumWithInc: UInt = value +^ incAmount.resize(width)
  val valueNext: UInt = (sumWithInc - decAmount.resize(width + 1)).resize(width)
  value := valueNext

  if (checkOverflow) {
    when(incAmount > decAmount) {
      assert(
        sumWithInc <= (U(maxValue, width + 1 bits) + decAmount.resize(width + 1)),
        s"UpDownCounter overflow (maxValue=$maxValue)"
      )
    }
  }
  if (checkUnderflow) {
    when(decAmount > incAmount) {
      assert(sumWithInc >= decAmount.resize(width + 1), "UpDownCounter underflow")
    }
  }

  override def implicitValue: UInt = value
}

object UpDownCounter {
  def apply(
      maxValue: Int,
      initValue: Int = 0,
      maxStep: Int = 1,
      inc: Bool = null,
      dec: Bool = null,
      checkOverflow: Boolean = true,
      checkUnderflow: Boolean = true
  ): UpDownCounter = {
    val ctr = new UpDownCounter(
      maxValue = maxValue,
      initValue = initValue,
      maxStep = maxStep,
      checkOverflow = checkOverflow,
      checkUnderflow = checkUnderflow
    )
    if (inc != null) when(inc) { ctr.increment() }
    if (dec != null) when(dec) { ctr.decrement() }
    ctr
  }
}
