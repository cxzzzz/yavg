package yavg.rtl.lib

import spinal.core._
import spinal.lib._

class StreamStack[T <: Data](dataGen: =>T, depth:Int) extends Component {

  val io = new Bundle {
    val push = slave Stream(dataGen)
    val pop = master Stream(dataGen)
    val occupancy = out UInt(log2Up(depth+1) bits)
    val availability = out UInt (log2Up(depth + 1) bits)
  }

  val stack = Reg(Vec.fill(depth)(dataGen))

  val pushPtr,popPtr =UInt(log2Up(depth+1) bits)
  //val ptr = Reg(SInt(log2Up(depth) + 1 bits)) init(-1)

  popPtr.setAsReg() init popPtr.getAllTrue
  popPtr := popPtr - io.pop.fire.asUInt + io.push.fire.asUInt

  pushPtr := popPtr + 1 - io.pop.fire.asUInt

  io.occupancy := popPtr + 1
  io.availability := (depth - 1) - popPtr

  io.pop.valid := popPtr =/= popPtr.getAllTrue
  io.pop.payload := stack(popPtr.resized)

  io.push.ready := pushPtr < depth // allow push when stack is full and pop
  when(io.push.fire){
    stack(pushPtr.resized) := io.push.payload
  }

}
