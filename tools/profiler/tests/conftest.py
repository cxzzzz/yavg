"""Shared synthetic builders and fixtures for yavg_profiler tests."""

from __future__ import annotations

from pathlib import Path
import numpy as np
import pytest
from wavekit import Waveform

from yavg_profiler.loader import CoreWaves, NodeWaves, WarpStatusWaves
from yavg_profiler.topology import (
    CoreParams,
    CoreTopology,
    IsaEntry,
    LinkInfo,
    NodeInfo,
    PluginInfo,
    WarpStatusInfo,
)


def wf(values: list[int], width: int, start_cycle: int = 10) -> Waveform:
    cycles = np.arange(start_cycle, start_cycle + len(values), dtype=np.uint64)
    return Waveform(
        np.array(values, dtype=np.uint64),
        cycles,
        cycles * 10,
        width=width,
    )


def wf_at(values: list[int], cycles: list[int], width: int) -> Waveform:
    c = np.array(cycles, dtype=np.uint64)
    return Waveform(np.array(values, dtype=np.uint64), c, c * 10, width=width)


def make_mini_topology(*, core_id: int = 0, core_path: str = "") -> CoreTopology:
    return CoreTopology(
        core_id=core_id,
        core_path=core_path,
        params=CoreParams(
            warp_num=2,
            thread_num_per_warp=4,
            xlen=32,
            pc_width=32,
            instr_width=32,
            uuid_width=0,
        ),
        plugins=(
            PluginInfo("SchedulePlugin", "SchedulePlugin", None, (), ("sel",)),
            PluginInfo("FetchPlugin", "FetchPlugin", None, ("fetch_in",), ("fetch_out",)),
            PluginInfo("IssuePlugin", "IssuePlugin", None, ("ctrl_up",), ("ctrl_dn",)),
            PluginInfo("SubPlugin", "SubPlugin", "IssuePlugin", (), ()),
        ),
        nodes=(
            NodeInfo(
                "sel",
                "SchedulePlugin",
                "sel_v",
                "sel_r",
                None,
                {"pc": "sel_pc", "warpId": "sel_w", "threadMask": "sel_tm"},
            ),
            NodeInfo("fetch_in", "FetchPlugin", "fi_v", "fi_r", None, {}),
            NodeInfo(
                "fetch_out",
                "FetchPlugin",
                "fo_v",
                "fo_r",
                None,
                {"pc": "fo_pc", "instr": "fo_instr", "threadMask": "fo_tm"},
            ),
            NodeInfo("ctrl_up", "IssuePlugin", "cu_v", "cu_r", "cu_c", {}),
            NodeInfo("ctrl_dn", "SubPlugin", "cd_v", "cd_r", "cd_c", {}),
        ),
        links=(
            LinkInfo("DirectLink", None, ("sel",), ("fetch_in",)),
            LinkInfo("StageLink", "FetchPlugin", ("fetch_in",), ("fetch_out",)),
            LinkInfo("DirectLink", None, ("fetch_out",), ("ctrl_up",)),
            LinkInfo("CtrlLink", "IssuePlugin", ("ctrl_up",), ("ctrl_dn",)),
        ),
        warp_status=WarpStatusInfo("aw", "sw", (), ()),
        isa=(
            IsaEntry("ADD", "IntAluPlugin", 0xFE00707F, 0x00000033),
            IsaEntry("LW", "LoadStorePlugin", 0x0000707F, 0x00002003),
        ),
    )


def make_mini_waves() -> CoreWaves:
    # 7 cycles covering all 5 CtrlLink states + all 3 throw causes:
    # 0: bubble       (up_v=0)
    # 1: fire         (up_v=1, dn_v=1, dn_c=0, dn_r=1)
    # 2: backpressure (up_v=1, dn_v=1, dn_c=0, dn_r=0)
    # 3: halt         (up_v=1, dn_v=0, up_r=0, up_c=0)
    # 4: throw(up_r)  (up_v=1, dn_v=0, up_r=1, up_c=0)
    # 5: throw(up_c)  (up_v=1, dn_v=0, up_r=0, up_c=1)
    # 6: throw(dn_c)  (up_v=1, dn_v=1, dn_c=1, dn_r=1)
    n = 7
    ref = wf([1] * n, width=1)
    return CoreWaves(
        ref=ref,
        window_start_cycle=10,
        window_end_cycle=10 + n,
        total_sim_cycles=20,
        warp_status=WarpStatusWaves(
            active_warps=wf([0b01, 0b11, 0b11, 0b11, 0b11, 0b00, 0b00], width=2),
            stalled_warps=wf([0b00, 0b01, 0b10, 0b01, 0b11, 0b01, 0b00], width=2),
            active_threads=(
                wf([0b1111, 0b1111, 0b0011, 0b0011, 0b0011, 0, 0], width=4),
                wf([0, 0b0111, 0b0111, 0b0111, 0b0111, 0, 0], width=4),
            ),
        ),
        nodes={
            "sel": NodeWaves(
                valid=wf([1, 0, 1, 1, 0, 0, 0], width=1),
                ready=wf([1, 1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={
                    "pc": wf([0x100, 0, 0x104, 0x100, 0, 0, 0], width=32),
                    "warpId": wf([0, 0, 0, 1, 0, 0, 0], width=1),
                    "threadMask": wf([0b1111, 0, 0b0011, 0b0111, 0, 0, 0], width=4),
                },
            ),
            "fetch_in": NodeWaves(
                valid=wf([1, 0, 1, 1, 0, 0, 0], width=1),
                ready=wf([1, 1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={},
            ),
            "fetch_out": NodeWaves(
                valid=wf([1, 0, 1, 1, 0, 0, 0], width=1),
                ready=wf([1, 1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={
                    "pc": wf([0x100, 0, 0x104, 0x100, 0, 0, 0], width=32),
                    "instr": wf([0x00000033, 0, 0x00002003, 0x00000033, 0, 0, 0], width=32),
                    "threadMask": wf([0b1111, 0, 0b0011, 0b0111, 0, 0, 0], width=4),
                },
            ),
            "ctrl_up": NodeWaves(
                valid=wf([0, 1, 1, 1, 1, 1, 1], width=1),
                ready=wf([1, 1, 0, 0, 1, 0, 1], width=1),
                cancel=wf([0, 0, 0, 0, 0, 1, 0], width=1),
                payloads={},
            ),
            "ctrl_dn": NodeWaves(
                valid=wf([0, 1, 1, 0, 0, 0, 1], width=1),
                ready=wf([1, 1, 0, 1, 1, 1, 1], width=1),
                cancel=wf([0, 0, 0, 0, 0, 0, 1], width=1),
                payloads={},
            ),
        },
    )


@pytest.fixture
def vector_add_case() -> Path:
    repo_root = Path(__file__).resolve().parents[3]
    case_dir = repo_root / "simWorkspace" / "YavgCore" / "vectorAdd"
    if not (case_dir / "wave.fst").exists():
        pytest.skip("simWorkspace/YavgCore/vectorAdd/wave.fst not generated")
    return case_dir
