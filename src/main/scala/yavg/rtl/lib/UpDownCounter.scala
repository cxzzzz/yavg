package yavg.rtl.lib

import spinal.core._

class UpDownCounter(
    val maxValue: Int,
    val initValue: Int = 0,
    val checkOverflow: Boolean = true,
    val checkUnderflow: Boolean = true
) extends ImplicitArea[UInt] {
  require(maxValue >= 1, s"UpDownCounter maxValue must be >= 1, got $maxValue")
  require(
    initValue >= 0 && initValue <= maxValue,
    s"UpDownCounter initValue ($initValue) must be in [0, $maxValue]"
  )

  val width: Int = log2Up(maxValue + 1)
  val value: UInt = Reg(UInt(width bits)) init initValue

  val willIncrement: Bool = False.allowOverride
  val willDecrement: Bool = False.allowOverride

  def increment(): Unit = willIncrement := True
  def decrement(): Unit = willDecrement := True

  val isEmpty: Bool = value === 0
  val isFull: Bool = value === maxValue

  val valueNext: UInt = UInt(width bits)
  valueNext := value + willIncrement.asUInt.resized - willDecrement.asUInt.resized
  value := valueNext

  if (checkOverflow) {
    when(willIncrement && !willDecrement) {
      assert(!isFull, s"UpDownCounter overflow (maxValue=$maxValue)")
    }
  }
  if (checkUnderflow) {
    when(willDecrement && !willIncrement) {
      assert(!isEmpty, "UpDownCounter underflow")
    }
  }

  override def implicitValue: UInt = value
}

object UpDownCounter {
  def apply(
      maxValue: Int,
      initValue: Int = 0,
      inc: Bool = null,
      dec: Bool = null,
      checkOverflow: Boolean = true,
      checkUnderflow: Boolean = true
  ): UpDownCounter = {
    val ctr = new UpDownCounter(
      maxValue = maxValue,
      initValue = initValue,
      checkOverflow = checkOverflow,
      checkUnderflow = checkUnderflow
    )
    if (inc != null) when(inc) { ctr.increment() }
    if (dec != null) when(dec) { ctr.decrement() }
    ctr
  }
}
