package yavg

import spinal.core._
import spinal.lib.misc.pipeline.Payload

case class GlobalParam(
                        pcWidth:Int = 32,
                        threadNumPerWarp:Int = 4,
                        warpNum:Int = 4 ,
                        uuidWidth:Int = 44,
                        instWidth:Int = 32,
                        xlen: Int = 32,
                        gpRegisterNum: Int = 32
                 ) extends AreaRoot {
  val iCacheAddWidth = pcWidth - 2
  val barrierNum: Int = warpNum / 2

  val PC = Payload(UInt(pcWidth bits))
  val WID = Payload(UInt(log2Up(warpNum) bits))
  val TMASK = Payload(Bits(threadNumPerWarp bits))
  val UUID = Payload(UInt(uuidWidth bits))
  val INSTR = Payload(Bits(instWidth bits))
}
