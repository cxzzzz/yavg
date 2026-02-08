package yavg.rtl.mem

import spinal.core._
import yavg.rtl.lib.MemBus

/*
class LocalMem[FT, TT](memSize:Int, bankNum:Int, portNum:Int, dataWidth:Int, addrWidth:Int, flagsGen: =>FT, tagGen: =>TT) extends Component {
    val io = new Bundle {
        val ports = Vec.fill(portNum) {
            MemBus(MemBusConfig(dataWidth, addrWidth, flagsGen, tagGen))
        }
    }

    val memDepth = memSize / (bankNum * dataWidth / 8)

    val banks = Vec.fill(bankNum){
        Mem(Bits(dataWidth bits), memDepth)
    }

}
*/
