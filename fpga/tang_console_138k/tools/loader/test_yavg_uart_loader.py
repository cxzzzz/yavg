#!/usr/bin/env python3
import importlib.util
import pathlib
import struct
import unittest


LOADER_PATH = pathlib.Path(__file__).with_name("yavg_uart_loader.py")
spec = importlib.util.spec_from_file_location("yavg_uart_loader", LOADER_PATH)
yavg_uart_loader = importlib.util.module_from_spec(spec)
spec.loader.exec_module(yavg_uart_loader)


class FakeLoaderDevice:
  def __init__(self):
    self.memory = {}
    self.started = None

  def handle(self, packet):
    if packet == b"\x55" * 8:
      return self.response(yavg_uart_loader.STATUS_SYNC, 0x55555555)

    if len(packet) < 2 or packet[0] != 0x59:
      return self.error(0x01)

    command = packet[1]
    if command == 0x01 and len(packet) == 10:
      address, value = struct.unpack("<II", packet[2:10])
      self.memory[address] = value
      return self.response(yavg_uart_loader.STATUS_OK)

    if command == 0x02 and len(packet) == 6:
      (address,) = struct.unpack("<I", packet[2:6])
      return self.response(yavg_uart_loader.STATUS_OK, self.memory.get(address, 0))

    if command == 0x03 and len(packet) == 10:
      self.started = struct.unpack("<II", packet[2:10])
      return self.response(yavg_uart_loader.STATUS_OK)

    return self.error(0x02)

  def response(self, status, data=0):
    return bytes([yavg_uart_loader.ACK, status]) + struct.pack("<I", data)

  def error(self, code):
    return bytes([yavg_uart_loader.ACK, yavg_uart_loader.STATUS_ERROR, code, 0, 0, 0])


class FakeSerialPort:
  def __init__(self, device=None, read_chunk_size=None):
    self.device = device or FakeLoaderDevice()
    self.read_chunk_size = read_chunk_size
    self.writes = []
    self.flushed = False
    self.input_reset = False
    self.pending = bytearray()

  def write(self, data):
    data = bytes(data)
    self.writes.append(data)
    self.pending.extend(self.device.handle(data))
    return len(data)

  def flush(self):
    self.flushed = True

  def read(self, count):
    if not self.pending:
      return b""
    if self.read_chunk_size is not None:
      count = min(count, self.read_chunk_size)
    data = bytes(self.pending[:count])
    del self.pending[:count]
    return data

  def reset_input_buffer(self):
    self.input_reset = True
    self.pending.clear()


class YavgUartLoaderTest(unittest.TestCase):
  def test_sync_loader_sends_sync_pattern_and_accepts_sync_status(self):
    port = FakeSerialPort(read_chunk_size=2)

    yavg_uart_loader.sync_loader(port)

    self.assertTrue(port.input_reset)
    self.assertTrue(port.flushed)
    self.assertEqual(port.writes, [b"\x55" * 8])

  def test_write_read_and_start_packets_are_little_endian(self):
    port = FakeSerialPort()

    yavg_uart_loader.write32(port, 0x12345678, 0xAABBCCDD)
    readback = yavg_uart_loader.read32(port, 0x12345678)
    yavg_uart_loader.start(port, 0x100, 0xCAFEBABE)

    self.assertEqual(readback, 0xAABBCCDD)
    self.assertEqual(port.device.started, (0x100, 0xCAFEBABE))
    self.assertEqual(port.writes[0], b"\x59\x01" + struct.pack("<II", 0x12345678, 0xAABBCCDD))
    self.assertEqual(port.writes[1], b"\x59\x02" + struct.pack("<I", 0x12345678))
    self.assertEqual(port.writes[2], b"\x59\x03" + struct.pack("<II", 0x100, 0xCAFEBABE))

  def test_load_image_pads_to_words_and_verifies(self):
    port = FakeSerialPort(read_chunk_size=1)

    yavg_uart_loader.load_image(port, 0x80000000, b"\x01\x02\x03\x04\x05", verify=True)

    self.assertEqual(port.device.memory[0x80000000], 0x04030201)
    self.assertEqual(port.device.memory[0x80000004], 0x00000005)

  def test_load_image_reports_verify_mismatch(self):
    class CorruptReadDevice(FakeLoaderDevice):
      def handle(self, packet):
        if len(packet) == 6 and packet[:2] == b"\x59\x02":
          return self.response(yavg_uart_loader.STATUS_OK, 0xDEADBEEF)
        return super().handle(packet)

    port = FakeSerialPort(CorruptReadDevice())

    with self.assertRaisesRegex(RuntimeError, "verify failed"):
      yavg_uart_loader.load_image(port, 0, b"\x11\x22\x33\x44", verify=True)

  def test_loader_error_status_raises(self):
    port = FakeSerialPort()

    with self.assertRaisesRegex(RuntimeError, "loader error code"):
      yavg_uart_loader.exchange(port, b"\x59\xff")

  def test_timeout_while_reading_response_raises(self):
    class SilentPort:
      def read(self, count):
        return b""

    with self.assertRaises(TimeoutError):
      yavg_uart_loader.read_exact(SilentPort(), 1)


if __name__ == "__main__":
  unittest.main()
