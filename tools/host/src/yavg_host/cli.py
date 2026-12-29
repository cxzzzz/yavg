from __future__ import annotations

import argparse
from pathlib import Path
import sys
import time

import serial

from .debugger import SystemDebuggerClient
from .platform import load_image, parse_platform_header
from .transport import FtdiJtagTransport


def _int_auto(s: str) -> int:
    return int(s, 0)


def _find_default_platform_header() -> Path:
    candidates = [
        Path("build/tang_console_138k/platform/yavg_platform.h"),
        Path("../../build/tang_console_138k/platform/yavg_platform.h"),
    ]
    for p in candidates:
        if p.exists():
            return p
    return candidates[0]


def _make_client(args: argparse.Namespace) -> SystemDebuggerClient:
    transport = FtdiJtagTransport(url=args.url, frequency=args.freq)
    client = SystemDebuggerClient(
        transport=transport,
        mode=args.mode,
        gw_chain=args.chain,
        rsp_shift_offset=args.rsp_offset,
    )
    return client


def _verify_image(client: SystemDebuggerClient, segments: list[tuple[int, bytes]], full: bool) -> None:
    for addr, data in segments:
        if not data:
            continue
        if full:
            got = client.read_bytes(addr, len(data))
            if got != data:
                for i, (g, e) in enumerate(zip(got, data)):
                    if g != e:
                        raise RuntimeError(
                            f"Verify mismatch at 0x{addr + i:08x}: got 0x{g:02x}, expected 0x{e:02x}"
                        )
        else:
            # Sample first and last aligned words for fast sanity check.
            check_len = min(4, len(data))
            got = client.read_bytes(addr, check_len)
            if got != data[:check_len]:
                raise RuntimeError(
                    f"Verify mismatch at 0x{addr:08x}: got {got.hex()}, expected {data[:check_len].hex()}"
                )
            if len(data) >= 8:
                tail_addr = (addr + len(data) - 4) & ~0x3
                off = tail_addr - addr
                if off >= 0 and off + 4 <= len(data):
                    got_tail = client.read_bytes(tail_addr, 4)
                    if got_tail != data[off : off + 4]:
                        raise RuntimeError(
                            f"Verify mismatch at 0x{tail_addr:08x}: got {got_tail.hex()}, expected {data[off : off + 4].hex()}"
                        )


def cmd_probe(args: argparse.Namespace) -> int:
    plat = parse_platform_header(Path(args.platform))
    client = _make_client(args)
    try:
        idcode = client.read_idcode()
        print(f"JTAG IDCODE : 0x{idcode:08x}")
        client.reset_and_flush()
        status = client.read_mem(plat.status_addr, 4)
        print(f"SOC_CTRL    : base=0x{plat.soc_ctrl_base:08x}, STATUS=0x{status:08x} (busy={status & 1}, pending={(status >> 1) & 1})")
        return 0
    finally:
        client.transport.close()


def cmd_peek(args: argparse.Namespace) -> int:
    client = _make_client(args)
    try:
        client.reset_and_flush()
        val = client.read_mem(args.addr, args.size)
        print(f"0x{args.addr:08x}: 0x{val:0{args.size * 2}x}")
        return 0
    finally:
        client.transport.close()


def cmd_poke(args: argparse.Namespace) -> int:
    client = _make_client(args)
    try:
        client.reset_and_flush()
        client.write_mem(args.addr, args.value, args.size)
        if args.verify:
            got = client.read_mem(args.addr, args.size)
            mask = (1 << (args.size * 8)) - 1
            if got != (args.value & mask):
                print(f"MISMATCH at 0x{args.addr:08x}: got 0x{got:x}, expected 0x{args.value & mask:x}", file=sys.stderr)
                return 1
            print(f"0x{args.addr:08x} <- 0x{got:0{args.size * 2}x} (verified)")
        return 0
    finally:
        client.transport.close()


def cmd_dump(args: argparse.Namespace) -> int:
    client = _make_client(args)
    try:
        client.reset_and_flush()
        data = client.read_bytes(args.addr, args.length)
        for off in range(0, len(data), 16):
            chunk = data[off : off + 16]
            hex_cols = " ".join(f"{b:02x}" for b in chunk)
            ascii_cols = "".join(chr(b) if 32 <= b < 127 else "." for b in chunk)
            print(f"0x{args.addr + off:08x}: {hex_cols:<47}  |{ascii_cols}|")
        return 0
    finally:
        client.transport.close()


def cmd_load(args: argparse.Namespace) -> int:
    img = load_image(Path(args.image), base_addr=args.base, entry_pc=args.start_pc)
    client = _make_client(args)
    try:
        client.reset_and_flush()
        t0 = time.monotonic()
        for addr, data in img.segments:
            client.write_bytes(addr, data)
        dt = time.monotonic() - t0
        rate = (img.total_bytes / 1024.0 / dt) if dt > 0 else 0.0
        print(f"Loaded {img.total_bytes} bytes ({len(img.segments)} segment(s), entry=0x{img.entry_pc:08x}) in {dt:.2f}s ({rate:.1f} KiB/s)")
        if args.verify or args.verify_full:
            _verify_image(client, img.segments, full=args.verify_full)
            print("Verify OK")
        return 0
    finally:
        client.transport.close()


def cmd_run(args: argparse.Namespace) -> int:
    plat = parse_platform_header(Path(args.platform))
    img = load_image(Path(args.image), base_addr=args.base, entry_pc=args.start_pc)
    uart: serial.Serial | None = None
    if args.uart:
        uart = serial.Serial(args.uart, baudrate=args.baud, timeout=0.05)
        uart.reset_input_buffer()

    client = _make_client(args)
    try:
        client.reset_and_flush()
        status = client.read_mem(plat.status_addr, 4)
        if status & 0x3:
            print(f"Warning: SOC_CTRL.STATUS=0x{status:08x} before launch", file=sys.stderr)

        t0 = time.monotonic()
        for addr, data in img.segments:
            client.write_bytes(addr, data)
        dt = time.monotonic() - t0
        print(f"Loaded {img.total_bytes} bytes in {dt:.2f}s (entry=0x{img.entry_pc:08x})", file=sys.stderr)

        if args.verify or args.verify_full:
            _verify_image(client, img.segments, full=args.verify_full)

        client.write_mem(plat.start_pc_addr, img.entry_pc, 4)
        client.write_mem(plat.start_arg_addr, args.arg, 4)
        client.write_mem(plat.ctrl_addr, 1, 4)

        deadline = time.monotonic() + args.timeout
        saw_done = False
        while time.monotonic() < deadline:
            if uart is not None:
                chunk = uart.read(uart.in_waiting or 1)
                if chunk:
                    sys.stdout.write(chunk.decode("utf-8", errors="replace"))
                    sys.stdout.flush()
            else:
                time.sleep(0.02)

            st = client.read_mem(plat.status_addr, 4)
            if (st & 0x3) == 0:
                saw_done = True
                break

        # Drain trailing UART TX bytes after kernel exits.
        if uart is not None:
            drain_until = time.monotonic() + 0.25
            while time.monotonic() < drain_until:
                chunk = uart.read(uart.in_waiting or 1)
                if chunk:
                    sys.stdout.write(chunk.decode("utf-8", errors="replace"))
                    sys.stdout.flush()
                    drain_until = time.monotonic() + 0.1

        if not saw_done:
            print(f"\nTimeout after {args.timeout}s waiting for kernel completion", file=sys.stderr)
            return 1

        if plat.kernel_cycles_lo_addr is not None and plat.kernel_cycles_hi_addr is not None:
            cyc_lo = client.read_mem(plat.kernel_cycles_lo_addr, 4)
            cyc_hi = client.read_mem(plat.kernel_cycles_hi_addr, 4)
            cycles = (cyc_hi << 32) | cyc_lo
            print(
                f"Kernel cycles: {cycles} ({cycles / 50e3:.3f} ms @ 50 MHz)",
                file=sys.stderr,
            )
        return 0
    finally:
        client.transport.close()
        if uart is not None:
            uart.close()


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="yavg-host", description="YAVG FPGA JTAG host loader & control CLI")
    parser.add_argument("--url", default=FtdiJtagTransport.DEFAULT_URL, help="pyftdi URL (default: BL616 Channel A)")
    parser.add_argument("--freq", type=float, default=2_000_000, help="JTAG TCK frequency in Hz (default: 2 MHz)")
    parser.add_argument("--mode", choices=("gw_jtag", "tap"), default="gw_jtag", help="JTAG frontend mode")
    parser.add_argument("--chain", type=int, choices=(1, 2), default=1, help="Gowin GW_JTAG chain (1=ER1, 2=ER2)")
    parser.add_argument("--rsp-offset", type=int, default=3, help="Leading TDO bit offset in gw_jtag read response")
    parser.add_argument("--platform", default=str(_find_default_platform_header()), help="Path to yavg_platform.h")

    sub = parser.add_subparsers(dest="command", required=True)

    p_probe = sub.add_parser("probe", help="Read JTAG IDCODE and SOC_CTRL.STATUS")
    p_probe.set_defaults(func=cmd_probe)

    p_peek = sub.add_parser("peek", help="Read 1/2/4 bytes from memory/MMIO")
    p_peek.add_argument("addr", type=_int_auto)
    p_peek.add_argument("--size", type=int, choices=(1, 2, 4), default=4)
    p_peek.set_defaults(func=cmd_peek)

    p_poke = sub.add_parser("poke", help="Write 1/2/4 bytes to memory/MMIO")
    p_poke.add_argument("addr", type=_int_auto)
    p_poke.add_argument("value", type=_int_auto)
    p_poke.add_argument("--size", type=int, choices=(1, 2, 4), default=4)
    p_poke.add_argument("--verify", action="store_true")
    p_poke.set_defaults(func=cmd_poke)

    p_dump = sub.add_parser("dump", help="Hexdump memory region")
    p_dump.add_argument("addr", type=_int_auto)
    p_dump.add_argument("length", type=_int_auto)
    p_dump.set_defaults(func=cmd_dump)

    p_load = sub.add_parser("load", help="Load an ELF or raw BIN image into memory")
    p_load.add_argument("image")
    p_load.add_argument("--base", type=_int_auto, default=0, help="Base address for raw .bin images")
    p_load.add_argument("--start-pc", type=_int_auto, default=None, help="Override entry PC")
    p_load.add_argument("--verify", action="store_true", help="Sample-verify first/last words per segment")
    p_load.add_argument("--verify-full", action="store_true", help="Read back and verify all loaded bytes")
    p_load.set_defaults(func=cmd_load)

    p_run = sub.add_parser("run", help="Load image, launch kernel via SOC_CTRL, and stream UART output")
    p_run.add_argument("image")
    p_run.add_argument("--base", type=_int_auto, default=0)
    p_run.add_argument("--start-pc", type=_int_auto, default=None)
    p_run.add_argument("--arg", type=_int_auto, default=0, help="Startup argument written to START_ARG")
    p_run.add_argument("--uart", default="/dev/tang_uart", help="UART device to stream (empty string disables)")
    p_run.add_argument("--baud", type=int, default=115200)
    p_run.add_argument("--timeout", type=float, default=10.0)
    p_run.add_argument("--verify", action="store_true")
    p_run.add_argument("--verify-full", action="store_true")
    p_run.set_defaults(func=cmd_run)

    args = parser.parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    raise SystemExit(main())
