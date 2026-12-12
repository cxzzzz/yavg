"""Unit and end-to-end tests for yavg_profiler."""

from __future__ import annotations

from pathlib import Path
import numpy as np
import pytest
from wavekit import Waveform

from yavg_profiler.analyzer import analyze_core, analyze_profile
from yavg_profiler.loader import (
    CoreWaves,
    NodeWaves,
    WarpStatusWaves,
    WindowSpec,
    load_waves,
)
from yavg_profiler.report import (
    format_diff,
    format_terminal_report,
    write_summary_json,
)
from yavg_profiler.topology import (
    CoreParams,
    CoreTopology,
    IsaEntry,
    LinkInfo,
    NodeInfo,
    PluginInfo,
    Topology,
    WarpStatusInfo,
    load_topology,
    resolve_input_paths,
)


def _wf(values: list[int], width: int, start_cycle: int = 10) -> Waveform:
    cycles = np.arange(start_cycle, start_cycle + len(values), dtype=np.uint64)
    return Waveform(
        np.array(values, dtype=np.uint64),
        cycles,
        cycles * 10,
        width=width,
    )


def _make_mini_topology() -> CoreTopology:
    return CoreTopology(
        core_id=0,
        core_path="",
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
        ),
        nodes=(
            NodeInfo(
                "sel",
                "SchedulePlugin",
                "sel_v",
                "sel_r",
                None,
                {"warpId": "sel_w", "threadMask": "sel_tm"},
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
            NodeInfo("ctrl_dn", "IssuePlugin", "cd_v", "cd_r", None, {}),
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


def test_conservation_and_ctrl_link_classification() -> None:
    core = _make_mini_topology()
    n = 6
    ref = _wf([1] * n, width=1)

    # CtrlLink 6 cycles covering all 5 states + both throw variants:
    # 0: bubble      (up_v=0)
    # 1: fire        (up_v=1, dn_v=1, dn_r=1)
    # 2: backpress   (up_v=1, dn_v=1, dn_r=0)
    # 3: root_stall  (up_v=1, dn_v=0, up_r=0, up_c=0)
    # 4: throw(r=1)  (up_v=1, dn_v=0, up_r=1, up_c=0)
    # 5: throw(c=1)  (up_v=1, dn_v=0, up_r=0, up_c=1)
    waves = CoreWaves(
        ref=ref,
        window_start_cycle=10,
        window_end_cycle=16,
        total_sim_cycles=20,
        warp_status=WarpStatusWaves(
            active_warps=_wf([0b01, 0b11, 0b11, 0b11, 0b11, 0b00], width=2),
            stalled_warps=_wf([0b00, 0b01, 0b10, 0b01, 0b11, 0b00], width=2),
        ),
        nodes={
            "sel": NodeWaves(
                valid=_wf([1, 0, 1, 1, 0, 0], width=1),
                ready=_wf([1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={
                    "warpId": _wf([0, 0, 0, 1, 0, 0], width=1),
                    "threadMask": _wf([0b1111, 0, 0b0011, 0b0111, 0, 0], width=4),
                },
            ),
            "fetch_in": NodeWaves(
                valid=_wf([1, 0, 1, 1, 0, 0], width=1),
                ready=_wf([1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={},
            ),
            "fetch_out": NodeWaves(
                valid=_wf([1, 0, 1, 1, 0, 0], width=1),
                ready=_wf([1, 1, 1, 1, 1, 1], width=1),
                cancel=None,
                payloads={
                    "pc": _wf([0x100, 0, 0x104, 0x100, 0, 0], width=32),
                    "instr": _wf([0x00000033, 0, 0x00002003, 0x00000033, 0, 0], width=32),
                    "threadMask": _wf([0b1111, 0, 0b0011, 0b0111, 0, 0], width=4),
                },
            ),
            "ctrl_up": NodeWaves(
                valid=_wf([0, 1, 1, 1, 1, 1], width=1),
                ready=_wf([1, 1, 0, 0, 1, 0], width=1),
                cancel=_wf([0, 0, 0, 0, 0, 1], width=1),
                payloads={},
            ),
            "ctrl_dn": NodeWaves(
                valid=_wf([0, 1, 1, 0, 0, 0], width=1),
                ready=_wf([1, 1, 0, 1, 1, 1], width=1),
                cancel=None,
                payloads={},
            ),
        },
    )

    summary = analyze_core(core, waves, top_n=5)

    assert summary.total_cycles == 6
    assert summary.warp_insts == 3
    assert summary.thread_insts == 4 + 2 + 3
    assert summary.warp_ipc == pytest.approx(0.5)
    assert summary.simt_efficiency == pytest.approx(9 / 12)

    # Warp accounting conservation
    for wa in summary.warp_accounting:
        assert wa.inactive + wa.issued + wa.ready_wait + wa.stalled == n
    w0, w1 = summary.warp_accounting
    assert (w0.issued, w0.ready_wait, w0.stalled, w0.inactive) == (2, 0, 3, 1)
    assert (w1.issued, w1.ready_wait, w1.stalled, w1.inactive) == (1, 1, 2, 2)

    # Node stats conservation
    for ns in summary.node_stats:
        assert ns.fire + ns.stall + ns.bubble + ns.cancel == n
    cu = next(ns for ns in summary.node_stats if ns.id == "ctrl_up")
    assert (cu.fire, cu.stall, cu.bubble, cu.cancel) == (2, 2, 1, 1)

    # CtrlLink 5-state classification and conservation
    assert len(summary.ctrl_link_stats) == 1
    cl = summary.ctrl_link_stats[0]
    assert cl.bubble == 1
    assert cl.fire == 1
    assert cl.backpressure == 1
    assert cl.root_stall == 1
    assert cl.throw == 2
    assert cl.bubble + cl.fire + cl.backpressure + cl.root_stall + cl.throw == n

    # Instruction mix & Hotspot PCs
    assert [(u.unit, u.count) for u in summary.unit_mix] == [
        ("IntAluPlugin", 2),
        ("LoadStorePlugin", 1),
    ]
    assert summary.hotspot_pcs[0].pc == "0x00000100"
    assert summary.hotspot_pcs[0].instr == "ADD"
    assert summary.hotspot_pcs[0].count == 2
    assert summary.hotspot_pcs[0].avg_lanes == pytest.approx(3.5)


def test_resolve_input_paths_and_report_diff(tmp_path: Path) -> None:
    case_dir = tmp_path / "YavgCore" / "vectorAdd"
    case_dir.mkdir(parents=True)
    fst = case_dir / "wave.fst"
    fst.write_bytes(b"")
    topo_file = tmp_path / "YavgCore" / "topology.json"
    topo_file.write_text("{}", encoding="utf-8")

    assert resolve_input_paths(case_dir) == (fst, topo_file)
    assert resolve_input_paths(fst) == (fst, topo_file)

    core = _make_mini_topology()
    topo = Topology(1, "YavgCore", "clk", "reset", (core,))
    waves = CoreWaves(
        ref=_wf([1, 1], width=1, start_cycle=1),
        window_start_cycle=1,
        window_end_cycle=3,
        total_sim_cycles=2,
        warp_status=WarpStatusWaves(
            active_warps=_wf([1, 1], width=2, start_cycle=1),
            stalled_warps=_wf([0, 1], width=2, start_cycle=1),
        ),
        nodes={
            n.id: NodeWaves(
                valid=_wf([1, 0], width=1, start_cycle=1),
                ready=_wf([1, 1], width=1, start_cycle=1),
                cancel=None,
                payloads={},
            )
            for n in core.nodes
        },
    )
    prof = analyze_profile(topo, [waves], fst_file=str(fst), topology_file=str(topo_file))
    text = format_terminal_report(prof)
    assert "YAVG Profile Report" in text

    p1 = tmp_path / "s1.json"
    p2 = tmp_path / "s2.json"
    write_summary_json(p1, prof)
    write_summary_json(p2, prof)
    diff_txt = format_diff(p1, p2)
    assert "YAVG Profile Diff" in diff_txt


def test_real_vector_add_fst_conservation() -> None:
    repo_root = Path(__file__).resolve().parents[3]
    case_dir = repo_root / "simWorkspace" / "YavgCore" / "vectorAdd"
    if not (case_dir / "wave.fst").exists():
        pytest.skip("simWorkspace/YavgCore/vectorAdd/wave.fst not generated")

    fst_path, topo_path = resolve_input_paths(case_dir)
    topo = load_topology(topo_path)
    waves = load_waves(fst_path, topo, window=WindowSpec(mode="kernel"))
    summary = analyze_profile(
        topo,
        waves,
        fst_file=str(fst_path),
        topology_file=str(topo_path),
        window_mode="kernel",
    )
    c = summary.cores[0]
    assert 0 < c.total_cycles < c.total_sim_cycles
    assert c.warp_insts > 0
    assert c.simt_efficiency > 0.8
    for wa in c.warp_accounting:
        assert wa.inactive + wa.issued + wa.ready_wait + wa.stalled == c.total_cycles
    for cl in c.ctrl_link_stats:
        assert (
            cl.fire + cl.root_stall + cl.backpressure + cl.throw + cl.bubble
            == c.total_cycles
        )
    assert abs(sum(u.count for u in c.unit_mix) - c.warp_insts) <= c.warp_num
