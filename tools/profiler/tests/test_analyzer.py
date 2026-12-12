"""Unit and end-to-end tests for yavg_profiler analyzer, report, topology, and CLI."""

from __future__ import annotations

import json
from pathlib import Path
import pytest

from conftest import make_mini_topology, make_mini_waves, wf
from yavg_profiler.analyzer import analyze_core, analyze_profile
from yavg_profiler.cli import main as cli_main
from yavg_profiler.loader import CoreWaves, NodeWaves, WarpStatusWaves, WindowSpec, load_waves
from yavg_profiler.report import (
    format_diff,
    format_terminal_report,
    write_summary_json,
)
from yavg_profiler.topology import Topology, load_topology, resolve_input_paths


def test_conservation_and_ctrl_link_classification() -> None:
    core = make_mini_topology()
    waves = make_mini_waves()
    n = waves.total_cycles

    summary = analyze_core(core, waves, top_n=5)

    assert summary.total_cycles == 7
    assert summary.warp_insts == 3
    assert summary.thread_insts == 4 + 2 + 3
    assert summary.warp_ipc == pytest.approx(3 / 7, abs=1e-5)
    assert summary.simt_efficiency == pytest.approx(9 / 12)

    # Warp accounting conservation (note cycle 5 has raw stalled=1 while inactive=1 -> ignored)
    for wa in summary.warp_accounting:
        assert wa.inactive + wa.issued + wa.ready_wait + wa.stalled == n
    w0, w1 = summary.warp_accounting
    assert (w0.issued, w0.ready_wait, w0.stalled, w0.inactive) == (2, 0, 3, 2)
    assert (w1.issued, w1.ready_wait, w1.stalled, w1.inactive) == (1, 1, 2, 3)

    # Node stats conservation (including dn.cancel on cycle 6)
    for ns in summary.node_stats:
        assert ns.fire + ns.stall + ns.bubble + ns.cancel == n
    cu = next(ns for ns in summary.node_stats if ns.id == "ctrl_up")
    cd = next(ns for ns in summary.node_stats if ns.id == "ctrl_dn")
    assert (cu.fire, cu.stall, cu.bubble, cu.cancel) == (3, 2, 1, 1)
    assert (cd.fire, cd.stall, cd.bubble, cd.cancel) == (1, 1, 4, 1)

    # CtrlLink 5-state classification: down.cancel on cycle 6 counts as throw, NOT fire
    assert len(summary.ctrl_link_stats) == 1
    cl = summary.ctrl_link_stats[0]
    assert cl.bubble == 1
    assert cl.fire == 1
    assert cl.backpressure == 1
    assert cl.root_stall == 1
    assert cl.throw == 3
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


def test_uninstrumented_valid_node_does_not_fabricate_fire() -> None:
    core = make_mini_topology()
    waves = make_mini_waves()
    waves.nodes["fetch_in"] = NodeWaves(valid=None, ready=None, cancel=None, payloads={})

    summary = analyze_core(core, waves)
    fi = next(ns for ns in summary.node_stats if ns.id == "fetch_in")
    assert (fi.fire, fi.stall, fi.cancel, fi.bubble) == (0, 0, 0, waves.total_cycles)


def test_resolve_input_paths_multicore_and_report_diff(tmp_path: Path) -> None:
    case_dir = tmp_path / "YavgCore" / "vectorAdd"
    case_dir.mkdir(parents=True)
    vcd = case_dir / "wave.vcd"
    vcd.write_bytes(b"")
    topo_file = tmp_path / "YavgCore" / "topology.json"
    topo_file.write_text("{}", encoding="utf-8")

    assert resolve_input_paths(case_dir) == (vcd, topo_file)
    assert resolve_input_paths(vcd) == (vcd, topo_file)

    c0 = make_mini_topology(core_id=0, core_path="cores_0")
    c1 = make_mini_topology(core_id=1, core_path="cores_1")
    topo = Topology(1, "YavgTop", "clk", "reset", (c0, c1))
    w0 = make_mini_waves()
    w1 = CoreWaves(
        ref=wf([1, 1], width=1, start_cycle=1),
        window_start_cycle=1,
        window_end_cycle=3,
        total_sim_cycles=2,
        warp_status=WarpStatusWaves(
            active_warps=wf([1, 1], width=2, start_cycle=1),
            stalled_warps=wf([0, 1], width=2, start_cycle=1),
        ),
        nodes={
            n.id: NodeWaves(
                valid=wf([1, 0], width=1, start_cycle=1),
                ready=wf([1, 1], width=1, start_cycle=1),
                cancel=None,
                payloads={},
            )
            for n in c1.nodes
        },
    )
    prof_base = analyze_profile(
        topo, [w0, w1], wave_file=str(vcd), topology_file=str(topo_file)
    )
    text = format_terminal_report(prof_base)
    assert "Core 0 (cores_0)" in text
    assert "Core 1 (cores_1)" in text
    assert "SubPlugin" in text

    # Compare 2-core baseline vs 1-core modified summary
    topo_single = Topology(1, "YavgTop", "clk", "reset", (c0,))
    prof_new = analyze_profile(
        topo_single, [w1], wave_file=str(vcd), topology_file=str(topo_file)
    )
    p1 = tmp_path / "base.json"
    p2 = tmp_path / "new.json"
    write_summary_json(p1, prof_base)
    write_summary_json(p2, prof_new)
    diff_txt = format_diff(p1, p2)
    assert "Core 0" in diff_txt
    assert "Core 1: only present in one summary" in diff_txt
    assert "CtrlLink RootStall changes" in diff_txt


def test_topology_version_validation(tmp_path: Path) -> None:
    bad = tmp_path / "topology.json"
    bad.write_text(
        json.dumps({"version": 99, "top": "X", "clock": "clk", "cores": []}),
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match="Unsupported topology.json version 99"):
        load_topology(bad)


def test_cli_emit_modes_and_errors(
    vector_add_case: Path, tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    # 1. text to stdout
    rc = cli_main(["analyze", str(vector_add_case), "--window", "kernel"])
    assert rc == 0
    out = capsys.readouterr().out
    assert "YAVG Profile Report" in out

    # 2. json to file + diff
    j1 = tmp_path / "s1.json"
    rc = cli_main(
        ["analyze", str(vector_add_case), "--window", "kernel", "--emit", "json", "-o", str(j1)]
    )
    assert rc == 0
    payload = json.loads(j1.read_text(encoding="utf-8"))
    assert "wave_file" in payload
    assert cli_main(["diff", str(j1), str(j1)]) == 0
    assert "YAVG Profile Diff" in capsys.readouterr().out

    # 3. pftrace to file
    pf = tmp_path / "out.pftrace"
    rc = cli_main(
        [
            "analyze",
            str(vector_add_case),
            "--window",
            "kernel",
            "--emit",
            "pftrace",
            "-o",
            str(pf),
        ]
    )
    assert rc == 0
    assert pf.stat().st_size > 0

    # 4. clean error exit on bad --cycles
    rc = cli_main(["analyze", str(vector_add_case), "--cycles", "abc:def"])
    assert rc == 2
    assert "error:" in capsys.readouterr().err


def test_real_vector_add_fst_conservation(vector_add_case: Path) -> None:
    wave_path, topo_path = resolve_input_paths(vector_add_case)
    topo = load_topology(topo_path)
    waves = load_waves(wave_path, topo, window=WindowSpec(mode="kernel"))
    summary = analyze_profile(
        topo,
        waves,
        wave_file=str(wave_path),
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
    # Verify CtrlLink down.cancel matches NodeStats fire on CtrlFlowPlugin_pre_wbNode
    node_map = {ns.id: ns for ns in c.node_stats}
    for cl in c.ctrl_link_stats:
        if cl.up_node == "CtrlFlowPlugin_pre_wbNode":
            assert cl.fire == node_map[cl.down_node].fire
    assert abs(sum(u.count for u in c.unit_mix) - c.warp_insts) <= c.warp_num
