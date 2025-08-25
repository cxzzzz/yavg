package yavg.rtl.lib

import spinal.core._
import spinal.lib._

class StreamStack[T <: Data](dataGen: =>T, depth:Int) extends Component {

  val io = new Bundle {
    val push = slave Stream(dataGen)
    val pop = master Stream(dataGen)
    val popPtr = out UInt(log2Up(depth) bits)
    val pushPtr = out UInt(log2Up(depth) bits)
    val empty, full = out Bool()
  }

  val stack = Reg(Vec.fill(depth)(dataGen))

  val pushPtr,popPtr =UInt(log2Up(depth) bits)
  val ptr = Reg(SInt(log2Up(depth) + 1 bits)) init(-1)

  io.empty := ptr < 0
  io.full := (ptr === depth - 1) && !io.pop.ready
  popPtr := ptr.asUInt.resized
  pushPtr := (ptr - io.pop.fire.asUInt.intoSInt + 1).asUInt.resized
  io.pushPtr := pushPtr
  io.popPtr := popPtr

  io.pop.valid := !io.empty
  io.pop.payload := stack(io.popPtr)

  io.push.ready := !io.full
  when(io.push.fire){
    stack(pushPtr) := io.push.payload
  }

  when(io.push.fire || io.pop.fire){
    ptr := ptr - io.pop.fire.asUInt.intoSInt + io.push.fire.asUInt.intoSInt
  }
}
