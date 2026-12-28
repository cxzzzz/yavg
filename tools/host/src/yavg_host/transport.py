from __future__ import annotations

from abc import ABC, abstractmethod
from pyftdi.bits import BitSequence
from pyftdi.jtag import JtagEngine


class JtagTransport(ABC):
    """Minimal JTAG scan-chain transport abstraction (FTDI MPSSE now, OpenOCD pluggable later)."""

    @abstractmethod
    def reset(self) -> None:
        """Reset TAP to Test-Logic-Reset then move to Run-Test/Idle."""

    @abstractmethod
    def shift_ir(self, value: int, width: int) -> None:
        """Shift `width` bits (LSB-first) into IR."""

    @abstractmethod
    def write_dr(self, value: int, width: int) -> None:
        """Shift `width` bits (LSB-first) into DR without waiting for TDO readback."""

    @abstractmethod
    def shift_dr(self, value: int, width: int) -> int:
        """Shift `width` bits (LSB-first) into DR and return captured TDO bits."""

    @abstractmethod
    def idle_clocks(self, cycles: int) -> None:
        """Toggle TCK in Run-Test/Idle so CDC transfers complete cleanly."""

    @abstractmethod
    def flush(self) -> None:
        """Flush any buffered write commands to the hardware adapter."""

    @abstractmethod
    def close(self) -> None:
        """Release underlying hardware adapter."""


class FtdiJtagTransport(JtagTransport):
    """Direct FT2232/BL616 MPSSE JTAG transport via pyftdi (Channel A on Tang Console 138K)."""

    DEFAULT_URL = "ftdi://0x0403:0x6010/1"

    def __init__(self, url: str = DEFAULT_URL, frequency: float = 2_000_000) -> None:
        self._engine = JtagEngine(trst=False, frequency=frequency)
        self._engine.configure(url)
        self._current_ir: tuple[int, int] | None = None

    def reset(self) -> None:
        self._current_ir = None
        self._engine.reset()
        self._engine.go_idle()

    def shift_ir(self, value: int, width: int) -> None:
        key = (value, width)
        if self._current_ir == key:
            return
        self._engine.write_ir(BitSequence(value, length=width))
        self._engine.go_idle()
        self._current_ir = key

    def write_dr(self, value: int, width: int) -> None:
        self._engine.write_dr(BitSequence(value, length=width))
        self._engine.go_idle()

    def shift_dr(self, value: int, width: int) -> int:
        seq = BitSequence(value, length=width)
        self._engine.change_state("shift_dr")
        out = self._engine.shift_and_update_register(seq)
        self._engine.go_idle()
        return int(out)

    def idle_clocks(self, cycles: int) -> None:
        while cycles > 0:
            chunk = min(cycles, 7)
            self._engine.write_tms(BitSequence(0, length=chunk))
            cycles -= chunk

    def flush(self) -> None:
        self._engine.sync()

    def close(self) -> None:
        self._engine.sync()
        self._engine.close()
