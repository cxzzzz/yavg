package yavg.rtl.socket

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

import yavg.rtl.core.schedule.BaseDcrs
import yavg.rtl.lib.CtrlState

/** Coordinates kernel launch: accepts DCRs when idle, drains/invalidates all caches, launches cores,
  * and stays busy (`baseDcrs.ready == False`) until all cores finish.
  */
class KernelLauncher(xlen: Int, coreNum: Int, cacheNum: Int) extends Component {
  val io = new Bundle {
    val baseDcrs = slave Stream (BaseDcrs(xlen))
    val cores = Vec(master Stream (BaseDcrs(xlen)), coreNum)
    val cacheInvs = Vec(master(Event), cacheNum)
  }

  private val savedDcrs = Reg(BaseDcrs(xlen))
  private val allCoresReady = io.cores.map(_.ready).andR

  private val fsm = new StateMachine {
    val idle: State = new CtrlState with EntryPoint {
      val dcrs = get(io.baseDcrs)
      whenCompleted {
        savedDcrs := dcrs
        goto(invalidating)
      }
    }
    val invalidating: State = new CtrlState {
      io.cacheInvs.foreach(put(_)(_ => ()))
      whenCompleted { goto(launching) }
    }
    val launching: State = new CtrlState {
      io.cores.foreach(put(_, synchronous = true)(_ := savedDcrs))
      whenCompleted { goto(working) }
    }
    val working: State = new State

    working.whenIsActive {
      when(allCoresReady) { goto(idle) }
    }
  }
}
