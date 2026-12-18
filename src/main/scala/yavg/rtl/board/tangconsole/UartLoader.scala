package yavg.rtl.board.tangconsole

import spinal.core._
import spinal.lib._
import spinal.lib.bus.bmb.{Bmb, BmbAccessParameter, BmbParameter, BmbSourceParameter}
import spinal.lib.com.uart.{Uart, UartCtrl, UartCtrlInitConfig}
import spinal.lib.fsm._
import yavg.YavgCoreParam
import yavg.rtl.core.schedule.BaseDcrs

case class UartLoaderConfig(baudrate: Int = 115200, syncCount: Int = 8)

object UartLoader {
  def bmbParam(cp: YavgCoreParam): BmbParameter =
    BmbAccessParameter(cp.addrWidth, cp.xlen)
      .addSources(
        1,
        BmbSourceParameter(
          contextWidth = 0,
          lengthWidth = log2Up(cp.xlen / 8),
          maximumPendingTransaction = 1
        )
      )
      .toBmbParameter()
}

class UartLoader(
    cp: YavgCoreParam,
    bmbParam: BmbParameter,
    uartConfig: UartCtrlInitConfig,
    loaderConfig: UartLoaderConfig = UartLoaderConfig()
) extends Component {
  require(bmbParam.access.dataWidth == 32, "UartLoader only supports 32-bit BMB data")
  require(bmbParam.access.canRead && bmbParam.access.canWrite && bmbParam.access.canMask)
  require(bmbParam.access.lengthWidth >= 2 && bmbParam.access.sources.contains(0) && bmbParam.access.contextWidth == 0)
  require(loaderConfig.syncCount > 0)

  val io = new Bundle {
    val uart = master(Uart())
    val bus = master(Bmb(bmbParam))
    val baseDcrs = master(Stream(new BaseDcrs(cp.xlen)))
    val active = out Bool ()
  }

  val uartCtrl = UartCtrl(config = uartConfig)
  io.uart <> uartCtrl.io.uart
  uartCtrl.io.write.setIdle()
  uartCtrl.io.read.setBlocked()

  io.bus.cmd.setIdle()
  io.bus.rsp.setBlocked()
  io.baseDcrs.setIdle()

  val active = RegInit(True)
  io.active := active

  val rxFire = uartCtrl.io.read.fire
  val rxByte = uartCtrl.io.read.payload

  val syncCounter = Reg(UInt(log2Up(loaderConfig.syncCount + 1) bits)) init 0
  val syncHit = rxFire && rxByte === B(0x55, 8 bits) && syncCounter === loaderConfig.syncCount - 1
  when(rxFire) {
    when(rxByte === B(0x55, 8 bits)) {
      when(!syncHit) {
        syncCounter := syncCounter + 1
      }
    } otherwise {
      syncCounter := 0
    }
  }
  when(syncHit) {
    syncCounter := 0
    active := True
  }

  val cmd = Reg(Bits(8 bits)) init 0
  val addr = Reg(UInt(32 bits)) init 0
  val data = Reg(Bits(32 bits)) init 0
  val byteIndex = Reg(UInt(3 bits)) init 0
  val respStatus = Reg(Bits(8 bits)) init 0
  val respData = Reg(Bits(32 bits)) init 0
  val respIndex = Reg(UInt(3 bits)) init 0
  val deactivateAfterResp = RegInit(False)
  private val isWriteCmd = cmd === B(0x01, 8 bits)

  def captureByte(target: Bits, index: UInt): Bits = {
    val next = Bits(target.getWidth bits)
    next := target
    for (i <- 0 until target.getWidth / 8) {
      when(index === i) {
        next(8 * i, 8 bits) := rxByte
      }
    }
    next
  }

  def responseByte(index: UInt): Bits = {
    val ret = Bits(8 bits)
    ret := B(0, 8 bits)
    switch(index) {
      is(0) { ret := B(0x79, 8 bits) }
      is(1) { ret := respStatus }
      is(2) { ret := respData(0, 8 bits) }
      is(3) { ret := respData(8, 8 bits) }
      is(4) { ret := respData(16, 8 bits) }
      is(5) { ret := respData(24, 8 bits) }
    }
    ret
  }

  val fsm = new StateMachine {
    val waitMagic: State = StateEntryPoint()
    val readCmd: State = new State
    val readAddr: State = new State
    val readData: State = new State
    val busCmd: State = new State
    val busRsp: State = new State
    val startDcr: State = new State
    val sendResp: State = new State

    always {
      when(syncHit) {
        respStatus := B(0x55, 8 bits)
        respData := B(0x55555555L, 32 bits)
        respIndex := 0
        deactivateAfterResp := False
        goto(sendResp)
      }
    }

    waitMagic.whenIsActive {
      uartCtrl.io.read.ready := True
      when(rxFire && rxByte === B(0x59, 8 bits)) {
        goto(readCmd)
      }
    }

    readCmd.whenIsActive {
      uartCtrl.io.read.ready := True
      when(rxFire) {
        cmd := rxByte
        byteIndex := 0
        when(rxByte === B(0x01, 8 bits) || rxByte === B(0x02, 8 bits) || rxByte === B(0x03, 8 bits)) {
          goto(readAddr)
        } otherwise {
          respStatus := B(0xee, 8 bits)
          respData := B(1, 32 bits)
          respIndex := 0
          deactivateAfterResp := False
          goto(sendResp)
        }
      }
    }

    readAddr.whenIsActive {
      uartCtrl.io.read.ready := True
      when(rxFire) {
        addr := captureByte(addr.asBits, byteIndex).asUInt
        byteIndex := byteIndex + 1
        when(byteIndex === 3) {
          when(isWriteCmd || cmd === B(0x03, 8 bits)) {
            byteIndex := 0
            goto(readData)
          } otherwise {
            when(captureByte(addr.asBits, byteIndex)(1 downto 0) =/= 0) {
              respStatus := B(0xee, 8 bits)
              respData := B(2, 32 bits)
              respIndex := 0
              deactivateAfterResp := False
              goto(sendResp)
            } otherwise {
              goto(busCmd)
            }
          }
        }
      }
    }

    readData.whenIsActive {
      uartCtrl.io.read.ready := True
      when(rxFire) {
        data := captureByte(data, byteIndex)
        byteIndex := byteIndex + 1
        when(byteIndex === 3) {
          when(cmd === B(0x03, 8 bits)) {
            goto(startDcr)
          } otherwise {
            when(addr(1 downto 0) =/= 0) {
              respStatus := B(0xee, 8 bits)
              respData := B(2, 32 bits)
              respIndex := 0
              deactivateAfterResp := False
              goto(sendResp)
            } otherwise {
              goto(busCmd)
            }
          }
        }
      }
    }

    busCmd.whenIsActive {
      io.bus.cmd.valid := True
      io.bus.cmd.source := 0
      when(isWriteCmd) {
        io.bus.cmd.setWrite()
      } otherwise {
        io.bus.cmd.setRead()
      }
      io.bus.cmd.address := addr.resized
      io.bus.cmd.length := 3
      io.bus.cmd.data := data
      io.bus.cmd.mask := B"1111"
      io.bus.cmd.last := True
      when(io.bus.cmd.fire) {
        goto(busRsp)
      }
    }

    busRsp.whenIsActive {
      io.bus.rsp.ready := True
      when(io.bus.rsp.fire) {
        respStatus := Mux(io.bus.rsp.isSuccess, B(0x00, 8 bits), B(0xee, 8 bits))
        respData := Mux(isWriteCmd, B(0, 32 bits), io.bus.rsp.data)
        respIndex := 0
        deactivateAfterResp := False
        goto(sendResp)
      }
    }

    startDcr.whenIsActive {
      io.baseDcrs.valid := True
      io.baseDcrs.payload.startupPC := addr.resized
      io.baseDcrs.payload.startupArg := data.resized
      when(io.baseDcrs.fire) {
        respStatus := B(0x00, 8 bits)
        respData := B(0, 32 bits)
        respIndex := 0
        deactivateAfterResp := True
        goto(sendResp)
      }
    }

    sendResp.whenIsActive {
      uartCtrl.io.write.valid := True
      uartCtrl.io.write.payload := responseByte(respIndex)
      when(uartCtrl.io.write.fire) {
        respIndex := respIndex + 1
        when(respIndex === 5) {
          when(deactivateAfterResp) {
            active := False
            deactivateAfterResp := False
          }
          goto(waitMagic)
        }
      }
    }
  }
}
