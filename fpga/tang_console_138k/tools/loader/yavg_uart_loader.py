#!/usr/bin/env python3
import argparse
import struct
import sys
import time


ACK = 0x79
STATUS_OK = 0x00
STATUS_SYNC = 0x55
STATUS_ERROR = 0xEE


def read_exact(port, count):
  data = bytearray()
  while len(data) < count:
    chunk = port.read(count - len(data))
    if not chunk:
      raise TimeoutError(f"timed out waiting for {count} response bytes, got {len(data)}")
    data.extend(chunk)
  return bytes(data)


def exchange(port, packet, expected_status=STATUS_OK):
  port.write(packet)
  port.flush()
  response = read_exact(port, 6)
  if response[0] != ACK:
    raise RuntimeError(f"bad ack byte 0x{response[0]:02x}: {response.hex()}")
  if response[1] != expected_status:
    if response[1] == STATUS_ERROR:
      raise RuntimeError(f"loader error code 0x{response[2]:02x}: {response.hex()}")
    raise RuntimeError(f"unexpected status 0x{response[1]:02x}: {response.hex()}")
  return response[2:6]


def sync_loader(port):
  port.reset_input_buffer()
  exchange(port, b"\x55" * 8, expected_status=STATUS_SYNC)


def write32(port, address, value):
  exchange(port, b"\x59\x01" + struct.pack("<II", address, value))


def read32(port, address):
  data = exchange(port, b"\x59\x02" + struct.pack("<I", address))
  return struct.unpack("<I", data)[0]


def start(port, pc, arg):
  exchange(port, b"\x59\x03" + struct.pack("<II", pc, arg))


def load_image(port, base, image, verify):
  padded = image + bytes((-len(image)) % 4)
  total_words = len(padded) // 4
  for index in range(total_words):
    address = base + index * 4
    value = struct.unpack_from("<I", padded, index * 4)[0]
    write32(port, address, value)
    if verify:
      actual = read32(port, address)
      if actual != value:
        raise RuntimeError(
          f"verify failed at 0x{address:08x}: expected 0x{value:08x}, got 0x{actual:08x}"
        )
    if total_words >= 64 and (index + 1) % max(1, total_words // 20) == 0:
      print(f"loaded {index + 1}/{total_words} words", file=sys.stderr)
  return padded


def verify_image(port, base, image):
  total_words = len(image) // 4
  for index in range(total_words):
    address = base + index * 4
    value = struct.unpack_from("<I", image, index * 4)[0]
    actual = read32(port, address)
    if actual != value:
      raise RuntimeError(
        f"verify failed at 0x{address:08x}: expected 0x{value:08x}, got 0x{actual:08x}"
      )


def repair_image(port, base, image, passes):
  total_words = len(image) // 4
  for pass_index in range(passes):
    fixed = 0
    for index in range(total_words):
      address = base + index * 4
      value = struct.unpack_from("<I", image, index * 4)[0]
      actual = read32(port, address)
      if actual != value:
        write32(port, address, value)
        fixed += 1
    print(f"repair pass {pass_index + 1}: rewrote {fixed} words", file=sys.stderr)
    if fixed == 0:
      return


def dump_words(port, base, count):
  for index in range(count):
    address = base + index * 4
    print(f"0x{address:08x}: 0x{read32(port, address):08x}")


def dump_words_repeat(port, base, count, repeats):
  for repeat in range(repeats):
    if repeats > 1:
      print(f"repeat {repeat + 1}/{repeats}")
    dump_words(port, base, count)


def main():
  parser = argparse.ArgumentParser(description="Load a YAVG kernel image over the FPGA UART loader")
  parser.add_argument("image", help="flat binary image to load")
  parser.add_argument("--port", required=True, help="serial port, e.g. /dev/ttyUSB0")
  parser.add_argument("--baud", type=int, default=115200, help="UART baud rate")
  parser.add_argument("--base", type=lambda x: int(x, 0), default=0, help="load base address")
  parser.add_argument("--start", type=lambda x: int(x, 0), default=0, help="startup PC")
  parser.add_argument("--arg", type=lambda x: int(x, 0), default=0, help="startup argument")
  parser.add_argument("--verify", action="store_true", help="read back every written word")
  parser.add_argument("--verify-after-load", action="store_true", help="read back the image after all writes complete")
  parser.add_argument("--repair-passes", type=int, default=0, help="rewrite mismatched words for N verify passes")
  parser.add_argument("--dump-words", type=int, default=0, help="dump N words from the load base after loading")
  parser.add_argument("--dump-repeats", type=int, default=1, help="repeat --dump-words N times")
  parser.add_argument("--skip-load", action="store_true", help="sync and debug an already-loaded image without writing it")
  parser.add_argument("--no-start", action="store_true", help="load/debug only, do not send START")
  parser.add_argument("--terminal", action="store_true", help="print UART output after START")
  args = parser.parse_args()

  try:
    import serial
  except ImportError as exc:
    raise SystemExit("pyserial is required: python3 -m pip install pyserial") from exc

  with open(args.image, "rb") as image_file:
    image = image_file.read()

  with serial.Serial(args.port, args.baud, timeout=1.0, write_timeout=1.0) as port:
    time.sleep(0.1)
    sync_loader(port)
    padded = image + bytes((-len(image)) % 4)
    if not args.skip_load:
      padded = load_image(port, args.base, image, args.verify)
      if args.repair_passes:
        repair_image(port, args.base, padded, args.repair_passes)
      if args.verify_after_load:
        verify_image(port, args.base, padded)
    if args.dump_words:
      dump_words_repeat(port, args.base, args.dump_words, args.dump_repeats)
    if args.no_start:
      return
    start(port, args.start, args.arg)
    print(f"started pc=0x{args.start:08x} arg=0x{args.arg:08x}", file=sys.stderr)

    if args.terminal:
      try:
        while True:
          data = port.read(1024)
          if data:
            sys.stdout.buffer.write(data)
            sys.stdout.buffer.flush()
      except KeyboardInterrupt:
        pass


if __name__ == "__main__":
  main()
