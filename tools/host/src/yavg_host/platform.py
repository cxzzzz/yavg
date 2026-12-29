from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
import re

from elftools.elf.elffile import ELFFile


@dataclass(frozen=True)
class PlatformInfo:
    soc_ctrl_base: int
    ctrl_offset: int
    status_offset: int
    start_pc_offset: int
    start_arg_offset: int
    kernel_cycles_lo_offset: int | None
    kernel_cycles_hi_offset: int | None
    defines: dict[str, int]

    @property
    def ctrl_addr(self) -> int:
        return self.soc_ctrl_base + self.ctrl_offset

    @property
    def status_addr(self) -> int:
        return self.soc_ctrl_base + self.status_offset

    @property
    def start_pc_addr(self) -> int:
        return self.soc_ctrl_base + self.start_pc_offset

    @property
    def start_arg_addr(self) -> int:
        return self.soc_ctrl_base + self.start_arg_offset

    @property
    def kernel_cycles_lo_addr(self) -> int | None:
        return None if self.kernel_cycles_lo_offset is None else self.soc_ctrl_base + self.kernel_cycles_lo_offset

    @property
    def kernel_cycles_hi_addr(self) -> int | None:
        return None if self.kernel_cycles_hi_offset is None else self.soc_ctrl_base + self.kernel_cycles_hi_offset


@dataclass(frozen=True)
class LoadImage:
    segments: list[tuple[int, bytes]]
    entry_pc: int

    @property
    def total_bytes(self) -> int:
        return sum(len(data) for _, data in self.segments)


_DEFINE_RE = re.compile(r"^\s*#define\s+([A-Za-z_][A-Za-z0-9_]*)\s+(0x[0-9a-fA-F]+|\d+)\b")


def parse_platform_header(header_path: Path) -> PlatformInfo:
    defines: dict[str, int] = {}
    for line in header_path.read_text(encoding="utf-8").splitlines():
        m = _DEFINE_RE.match(line)
        if m:
            defines[m.group(1)] = int(m.group(2), 0)

    def req(name: str) -> int:
        if name not in defines:
            raise ValueError(f"Missing `#define {name}` in {header_path}")
        return defines[name]

    return PlatformInfo(
        soc_ctrl_base=req("SOC_CTRL_BASE_ADDR"),
        ctrl_offset=req("SOC_CTRL_CTRL_OFFSET"),
        status_offset=req("SOC_CTRL_STATUS_OFFSET"),
        start_pc_offset=req("SOC_CTRL_START_PC_OFFSET"),
        start_arg_offset=req("SOC_CTRL_START_ARG_OFFSET"),
        kernel_cycles_lo_offset=defines.get("SOC_CTRL_KERNEL_CYCLES_LO_OFFSET"),
        kernel_cycles_hi_offset=defines.get("SOC_CTRL_KERNEL_CYCLES_HI_OFFSET"),
        defines=defines,
    )


def load_image(path: Path, base_addr: int = 0, entry_pc: int | None = None) -> LoadImage:
    raw = path.read_bytes()
    if raw[:4] == b"\x7fELF":
        segments: list[tuple[int, bytes]] = []
        with path.open("rb") as f:
            elf = ELFFile(f)
            elf_entry = int(elf.header["e_entry"])
            for seg in elf.iter_segments():
                if seg["p_type"] != "PT_LOAD":
                    continue
                filesz = int(seg["p_filesz"])
                if filesz == 0:
                    continue
                # Load at LMA (p_paddr) so startup code copies .data/.got/.local.data from ROM LMA.
                lma = int(seg["p_paddr"])
                segments.append((lma, seg.data()))
        return LoadImage(segments=segments, entry_pc=elf_entry if entry_pc is None else entry_pc)

    return LoadImage(
        segments=[(base_addr, raw)],
        entry_pc=base_addr if entry_pc is None else entry_pc,
    )
