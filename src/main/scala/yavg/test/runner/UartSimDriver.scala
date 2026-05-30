package yavg.test.runner

import spinal.core.Bool
import spinal.core.ClockDomain
import spinal.core.IntToBuilder
import spinal.core.sim._

import scala.language.postfixOps

class UartSimDriver(txToDut: Bool,
                    rxFromDut: Bool,
                    cd: ClockDomain,
                    baudrate: Int = 115200,
                    baudCyclesOverride: Option[Int] = None,
                    baudPeriodOverride: Option[Long] = None,
                    dataBits: Int = 8,
                    stopBits: Int = 1) {
  require(dataBits > 0 && dataBits <= 8, s"Unsupported UART dataBits: $dataBits")
  require(stopBits > 0, s"Unsupported UART stopBits: $stopBits")

  private val baudPeriod = baudPeriodOverride.getOrElse(((1 ps).toHertz / baudrate).toLong)
  private val baudCycles = baudCyclesOverride.getOrElse(1)

  txToDut #= true

  private def waitBaud(): Unit = cd.waitSampling(baudCycles)

  private def waitBaudTime(): Unit = sleep(baudPeriod)

  def sendByte(value: Int): Unit = {
    txToDut #= false
    waitBaud()
    for(bitId <- 0 until dataBits) {
      txToDut #= (((value >> bitId) & 1) != 0)
      waitBaud()
    }
    for(_ <- 0 until stopBits) {
      txToDut #= true
      waitBaud()
    }
  }

  def sendBytes(bytes: Seq[Int]): Unit = bytes.foreach(sendByte)

  def recvByte(): Int = {
    waitUntil(rxFromDut.toBoolean == true)
    waitUntil(rxFromDut.toBoolean == false)
    sleep(baudPeriod / 2)
    assert(!rxFromDut.toBoolean, "UART start bit glitch")
    sleep(baudPeriod)

    var value = 0
    for(bitId <- 0 until dataBits) {
      if(rxFromDut.toBoolean) value |= 1 << bitId
      waitBaudTime()
    }
    for(stopId <- 0 until stopBits) {
      assert(rxFromDut.toBoolean, "UART stop bit error")
      if(stopId != stopBits - 1) waitBaudTime()
    }
    value
  }

  def recvBytes(count: Int): Seq[Int] = (0 until count).map(_ => recvByte())
}
