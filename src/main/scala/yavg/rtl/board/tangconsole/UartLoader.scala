package yavg.rtl.board.tangconsole

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi.{Axi4, Axi4Config, Axi4Shared}
import spinal.lib.com.uart.{Uart, UartCtrl, UartCtrlInitConfig}
import spinal.lib.fsm._
import yavg.rtl.core.schedule.BaseDcrs

case class UartLoaderConfig(baudrate: Int = 115200, syncCount: Int = 8)

class UartLoader(cp: yavg.YavgCoreParam,
                 axiConfig: Axi4Config,
                 uartConfig: UartCtrlInitConfig,
                 loaderConfig: UartLoaderConfig = UartLoaderConfig()) extends Component {
  require(axiConfig.dataWidth == 32, "UartLoader first version only supports 32-bit AXI data")
  require(loaderConfig.syncCount > 0)

  val io = new Bundle {
    val uart = master(Uart())
    val axi = master(Axi4Shared(axiConfig))
    val baseDcrs = master(Stream(new BaseDcrs(cp.xlen)))
    val active = out Bool()
  }
  val axi = io.axi.copy()
  axi >> io.axi

  val uartCtrl = UartCtrl(config = uartConfig)
  io.uart <> uartCtrl.io.uart
  uartCtrl.io.write.valid := False
  uartCtrl.io.write.payload := B(0, 8 bits)

  axi.arw.valid := False
  axi.arw.payload.assignDontCare()
  axi.arw.addr := 0
  axi.arw.write := False
  if(axiConfig.useLen) axi.arw.len := 0
  if(axiConfig.useSize) axi.arw.size := log2Up(axiConfig.bytePerWord)
  if(axiConfig.useBurst) axi.arw.burst := Axi4.burst.INCR
  if(axiConfig.useLock) axi.arw.lock := Axi4.lock.NORMAL
  if(axiConfig.useCache) axi.arw.cache := B"0000"
  if(axiConfig.useQos) axi.arw.qos := 0
  if(axiConfig.useProt) axi.arw.prot := B"010"
  if(axiConfig.useRegion) axi.arw.region := 0
  if(axiConfig.useId) axi.arw.id := 0

  axi.w.valid := False
  axi.w.payload.assignDontCare()
  axi.w.data := B(0, axiConfig.dataWidth bits)
  if(axiConfig.useStrb) axi.w.strb := B(axiConfig.bytePerWord bits, default -> true)
  if(axiConfig.useLast) axi.w.last := True

  axi.b.ready := False
  axi.r.ready := False

  io.baseDcrs.valid := False
  io.baseDcrs.payload.startupPC := 0
  io.baseDcrs.payload.startupArg := 0

  val active = RegInit(True)
  io.active := active

  val rxReady = Bool()
  uartCtrl.io.read.ready := rxReady
  rxReady := False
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
  val sendSyncAck = RegInit(False)
  val deactivateAfterResp = RegInit(False)

  def captureByte(target: Bits, index: UInt): Bits = {
    val next = Bits(target.getWidth bits)
    next := target
    for(i <- 0 until target.getWidth / 8) {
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
    val axiWrite: State = new State
    val axiWriteRsp: State = new State
    val axiReadCmd: State = new State
    val axiReadRsp: State = new State
    val startDcr: State = new State
    val sendResp: State = new State

    always {
      when(syncHit) {
        respStatus := B(0x55, 8 bits)
        respData := B(0x55555555L, 32 bits)
        respIndex := 0
        sendSyncAck := True
        deactivateAfterResp := False
        goto(sendResp)
      }
    }

    waitMagic.whenIsActive {
      rxReady := True
      when(rxFire && rxByte === B(0x59, 8 bits)) {
        goto(readCmd)
      }
    }

    readCmd.whenIsActive {
      rxReady := True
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
      rxReady := True
      when(rxFire) {
        addr := captureByte(addr.asBits, byteIndex).asUInt
        byteIndex := byteIndex + 1
        when(byteIndex === 3) {
          when(cmd === B(0x01, 8 bits) || cmd === B(0x03, 8 bits)) {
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
              goto(axiReadCmd)
            }
          }
        }
      }
    }

    readData.whenIsActive {
      rxReady := True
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
              goto(axiWrite)
            }
          }
        }
      }
    }

    axiWrite.whenIsActive {
      axi.arw.valid := True
      axi.arw.addr := addr.resized
      axi.arw.write := True
      axi.w.valid := True
      axi.w.data := data
      when(axi.arw.fire && axi.w.fire) {
        goto(axiWriteRsp)
      }
    }

    axiWriteRsp.whenIsActive {
      axi.b.ready := True
      when(axi.b.fire) {
        respStatus := Mux(axi.b.resp === Axi4.resp.OKAY, B(0x00, 8 bits), B(0xee, 8 bits))
        respData := B(0, 32 bits)
        respIndex := 0
        deactivateAfterResp := False
        goto(sendResp)
      }
    }

    axiReadCmd.whenIsActive {
      axi.arw.valid := True
      axi.arw.addr := addr.resized
      axi.arw.write := False
      when(axi.arw.fire) {
        goto(axiReadRsp)
      }
    }

    axiReadRsp.whenIsActive {
      axi.r.ready := True
      when(axi.r.fire) {
        respStatus := Mux(axi.r.resp === Axi4.resp.OKAY, B(0x00, 8 bits), B(0xee, 8 bits))
        respData := axi.r.data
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
          sendSyncAck := False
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
