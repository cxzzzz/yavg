from __future__ import annotations

from dataclasses import dataclass
from typing import Literal

from .transport import JtagTransport

JtagMode = Literal["gw_jtag", "tap"]


@dataclass(frozen=True)
class DebuggerRsp:
    valid: bool
    error: bool
    data: int


class SystemDebuggerClient:
    """Host driver for SpinalHDL SystemDebugger over either Gowin GW_JTAG (ER1/ER2) or raw JtagTap.

    Protocol matches `SystemDebuggerDriver.scala`:
      - 75-bit cmd payload:
          bit[7:0]   = header (0 => mem.cmd, 0xff => no-op resync)
          bit[39:8]  = address (32b)
          bit[71:40] = data (32b, pre-shifted by (addr & 3) * 8 for sub-word writes)
          bit[72]    = wr (1=write, 0=read)
          bit[74:73] = size (log2(byte_count): 0=1B, 1=2B, 2=4B)
      - 34-bit rsp payload:
          bit[0]     = valid
          bit[1]     = error
          bit[33:2]  = data (32b)
    """

    GOWIN_IR_WIDTH = 8
    GOWIN_IR_IDCODE = 0x11
    GOWIN_IR_ER1 = 0x42
    GOWIN_IR_ER2 = 0x43

    TAP_IR_WIDTH = 4
    TAP_IR_IDCODE = 1
    TAP_IR_WRITE = 2
    TAP_IR_READ = 3

    def __init__(
        self,
        transport: JtagTransport,
        mode: JtagMode = "gw_jtag",
        gw_chain: int = 1,
        rsp_shift_offset: int = 3,
    ) -> None:
        if mode not in ("gw_jtag", "tap"):
            raise ValueError(f"Unsupported mode: {mode}")
        if gw_chain not in (1, 2):
            raise ValueError(f"gw_chain must be 1 (ER1) or 2 (ER2), got {gw_chain}")
        self.transport = transport
        self.mode = mode
        self.gw_er_ir = self.GOWIN_IR_ER1 if gw_chain == 1 else self.GOWIN_IR_ER2
        # 2-bit JtagInstructionWrapper header + 1-cycle GW_JTAG internal register stage.
        self.rsp_shift_offset = rsp_shift_offset

    def read_idcode(self) -> int:
        self.transport.reset()
        if self.mode == "gw_jtag":
            self.transport.shift_ir(self.GOWIN_IR_IDCODE, self.GOWIN_IR_WIDTH)
        else:
            self.transport.shift_ir(self.TAP_IR_IDCODE, self.TAP_IR_WIDTH)
        return self.transport.shift_dr(0, 32)

    def reset_and_flush(self) -> None:
        self.transport.reset()
        # Resync FlowCCUnsafeByToggle / StreamFragmentBitsDispatcher after boot transient.
        self._send_cmd(0xFF)
        self.transport.idle_clocks(8)
        self.transport.flush()

    def _send_cmd(self, cmd75: int) -> None:
        if self.mode == "gw_jtag":
            self.transport.shift_ir(self.gw_er_ir, self.GOWIN_IR_WIDTH)
            # JtagBridgeNoTap header=2'b00 (write cmd) + 75b cmd + 1 trailing bit so GW_JTAG's
            # shift_dr_capture_dr_o deassertion flushes the last registered bit with last=1.
            self.transport.write_dr((cmd75 << 2) | 0b00, 78)
        else:
            self.transport.shift_ir(self.TAP_IR_WRITE, self.TAP_IR_WIDTH)
            self.transport.write_dr(cmd75, 75)
        self.transport.idle_clocks(4)

    def _read_rsp(self) -> DebuggerRsp:
        if self.mode == "gw_jtag":
            self.transport.shift_ir(self.gw_er_ir, self.GOWIN_IR_WIDTH)
            # Header=2'b01 (read rsp), followed by 34-bit response (add 1 extra bit margin if shifted).
            width = 34 + self.rsp_shift_offset
            raw = self.transport.shift_dr(0b01, width)
            rsp34 = (raw >> self.rsp_shift_offset) & ((1 << 34) - 1)
        else:
            self.transport.shift_ir(self.TAP_IR_READ, self.TAP_IR_WIDTH)
            rsp34 = self.transport.shift_dr(0, 34)

        valid = bool(rsp34 & 1)
        error = bool((rsp34 >> 1) & 1)
        data = (rsp34 >> 2) & 0xFFFFFFFF
        return DebuggerRsp(valid=valid, error=error, data=data)

    @staticmethod
    def _encode_cmd(addr: int, data: int, size_bytes: int, write: bool) -> int:
        if size_bytes not in (1, 2, 4):
            raise ValueError(f"Unsupported access size: {size_bytes}")
        if (addr & 0x3) + size_bytes > 4:
            raise ValueError(f"Access crosses 32-bit word boundary: addr=0x{addr:08x}, size={size_bytes}")
        size_log2 = {1: 0, 2: 1, 4: 2}[size_bytes]
        aligned_data = (data & ((1 << (size_bytes * 8)) - 1)) << ((addr & 0x3) * 8) if write else 0
        return (
            ((addr & 0xFFFFFFFF) << 8)
            | ((aligned_data & 0xFFFFFFFF) << 40)
            | ((1 if write else 0) << 72)
            | (size_log2 << 73)
        )

    def write_mem(self, addr: int, data: int, size_bytes: int = 4, flush: bool = True) -> None:
        self._send_cmd(self._encode_cmd(addr, data, size_bytes, write=True))
        if flush:
            self.transport.flush()

    def read_mem(self, addr: int, size_bytes: int = 4, retry_limit: int = 100) -> int:
        self._send_cmd(self._encode_cmd(addr, 0, size_bytes, write=False))
        for _ in range(retry_limit):
            rsp = self._read_rsp()
            if rsp.valid:
                if rsp.error:
                    raise RuntimeError(f"JTAG read error at 0x{addr:08x}")
                mask = (1 << (size_bytes * 8)) - 1
                return rsp.data & mask
        raise TimeoutError(f"JTAG read timeout at 0x{addr:08x}")

    def write_bytes(self, addr: int, data: bytes) -> None:
        i = 0
        n = len(data)
        while i < n:
            cur = addr + i
            rem = n - i
            size = 4 if (cur % 4 == 0 and rem >= 4) else (2 if (cur % 2 == 0 and rem >= 2) else 1)
            val = int.from_bytes(data[i : i + size], "little")
            self.write_mem(cur, val, size, flush=False)
            i += size
        self.transport.flush()

    def read_bytes(self, addr: int, length: int) -> bytes:
        out = bytearray()
        i = 0
        while i < length:
            cur = addr + i
            rem = length - i
            size = 4 if (cur % 4 == 0 and rem >= 4) else (2 if (cur % 2 == 0 and rem >= 2) else 1)
            val = self.read_mem(cur, size)
            out.extend(val.to_bytes(size, "little"))
            i += size
        return bytes(out)
