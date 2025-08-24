package yavg.rtl.lib

object BigIntUtil {
  def signed(value: BigInt, width:Int = 32): BigInt = {
    if(value < 0) value else {
      assert(value < (BigInt(1) << width))
      val sign: Boolean = ((value >> (width - 1)) & 1) == 1
      if (sign) {
        value - (BigInt(1) << width)
      }
      else {
        value
      }
    }
  }

  def unsigned(value: BigInt, width:Int = 32): BigInt = if(value < 0) {
    val bias = BigInt(1) << ((value.abs.bitLength / width + 1) * width)
    mask( value + bias, width)
  } else {
    mask(value, width)
  }

  def mask(value: BigInt , width:Int): BigInt = {
    assert(value >= 0)
    value & ((BigInt(1) << width) - 1)
  }
}
