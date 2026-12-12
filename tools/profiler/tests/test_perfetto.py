"""Unit and end-to-end tests for native Perfetto (.pftrace) export."""

from __future__ import annotations

from collections import defaultdict
from pathlib import Path
from typing import Any

from perfetto.protos.perfetto.trace import perfetto_trace_pb2 as pb

from conftest import make_mini_topology, make_mini_waves, wf_at
from yavg_profiler.analyzer import analyze_core
from yavg_profiler.loader import CoreWaves, NodeWaves, WindowSpec, load_waves
from yavg_profiler.perfetto import TraceOptions, build_pftrace, write_pftrace
from yavg_profiler.topology import Topology, load_topology, resolve_input_paths


def _parse_pftrace(
    data: bytes,
) -> tuple[
    dict[int, Any],
    dict[int, list[tuple[int, int, str, str, dict[str, Any]]]],
    dict[int, list[tuple[int, float]]],
]:
    """Parse .pftrace bytes simulating Perfetto's TraceSorter (timestamp, stream_idx).

    Also enforces:
    - per-sequence monotonic timestamps & SEQ_INCREMENTAL_STATE_CLEARED on first event
    - max slice nesting depth <= 1 and zero 0-duration slices on every track
    """
    trace = pb.Trace()
    trace.ParseFromString(data)

    tracks: dict[int, Any] = {}
    event_packets: list[tuple[int, int, pb.TracePacket]] = []
    last_seq_ts: dict[int, int] = {}

    for idx, pkt in enumerate(trace.packet):
        if pkt.HasField("track_descriptor"):
            td = pkt.track_descriptor
            tracks[td.uuid] = td
        elif pkt.HasField("track_event"):
            seq = pkt.trusted_packet_sequence_id
            assert seq > 0
            if seq not in last_seq_ts:
                assert pkt.sequence_flags & pb.TracePacket.SEQ_INCREMENTAL_STATE_CLEARED
            else:
                assert pkt.timestamp >= last_seq_ts[seq], (
                    f"Backward timestamp on sequence {seq}: {pkt.timestamp} < {last_seq_ts[seq]}"
                )
            last_seq_ts[seq] = pkt.timestamp
            event_packets.append((pkt.timestamp, idx, pkt))

    # Stable sort by (timestamp, stream_index) matching Perfetto TraceSorter
    event_packets.sort(key=lambda item: (item[0], item[1]))

    stacks: dict[int, list[tuple[int, str, str, dict[str, Any]]]] = defaultdict(list)
    slices: dict[int, list[tuple[int, int, str, str, dict[str, Any]]]] = defaultdict(list)
    counters: dict[int, list[tuple[int, float]]] = defaultdict(list)

    for _, _, pkt in event_packets:
        ev = pkt.track_event
        if ev.type == pb.TrackEvent.TYPE_COUNTER:
            counters[ev.track_uuid].append((pkt.timestamp, ev.double_counter_value))
        elif ev.type == pb.TrackEvent.TYPE_SLICE_BEGIN:
            ann: dict[str, Any] = {}
            for a in ev.debug_annotations:
                if a.HasField("string_value"):
                    ann[a.name] = a.string_value
                elif a.HasField("int_value"):
                    ann[a.name] = a.int_value
            cat = ev.categories[0] if ev.categories else ""
            stacks[ev.track_uuid].append((pkt.timestamp, ev.name, cat, ann))
            assert len(stacks[ev.track_uuid]) <= 1, (
                f"Overlapping/nested slices on track {ev.track_uuid} at ts={pkt.timestamp}: "
                f"{stacks[ev.track_uuid]}"
            )
        elif ev.type == pb.TrackEvent.TYPE_SLICE_END:
            assert stacks[ev.track_uuid], f"Unmatched SLICE_END on track {ev.track_uuid}"
            ts, name, cat, ann = stacks[ev.track_uuid].pop()
            dur = pkt.timestamp - ts
            assert dur > 0, f"Zero/negative duration slice {name!r} at ts={ts}"
            slices[ev.track_uuid].append((ts, dur, name, cat, ann))

    assert all(not st for st in stacks.values()), f"Unclosed Perfetto slices: {stacks}"
    return tracks, slices, counters


def _child_by_name(tracks: dict[int, Any], parent_uuid: int, name: str) -> Any:
    matches = [
        td for td in tracks.values() if td.parent_uuid == parent_uuid and td.name == name
    ]
    assert len(matches) == 1, f"Expected 1 child named {name!r} under {parent_uuid}, got {matches}"
    return matches[0]


def test_pftrace_hierarchy_ordering_rle_and_detail(tmp_path: Path) -> None:
    core = make_mini_topology()
    topo = Topology(1, "YavgCore", "clk", "reset", (core,))
    waves = make_mini_waves()
    summary = analyze_core(core, waves)

    # 1. Full detail mode
    data, notices = build_pftrace(
        topo, [waves], options=TraceOptions(detail="full", bin_cycles=2)
    )
    assert notices == []
    tracks, slices, counters = _parse_pftrace(data)

    core_td = _child_by_name(tracks, 0, "Core 0 (<top>)")
    counters_td = _child_by_name(tracks, core_td.uuid, "Counters")
    warps_td = _child_by_name(tracks, core_td.uuid, "Warps")
    hot_td = _child_by_name(tracks, core_td.uuid, "Hot Stalls")
    pipe_td = _child_by_name(tracks, core_td.uuid, "Pipeline")

    # Counters start at exact window_start_cycle (no bin/2 right shift) and effective Stalled Warps
    for cname in ("Warp IPC", "Thread IPC", "Active Warps", "Stalled Warps", "Active Threads"):
        c_td = _child_by_name(tracks, counters_td.uuid, cname)
        assert counters[c_td.uuid][0][0] == 10
    stalled_c_td = _child_by_name(tracks, counters_td.uuid, "Stalled Warps")
    # Cycle 5 has raw stalled=1 while inactive -> effective stalled in bin [14,16) must exclude it
    assert counters[stalled_c_td.uuid][2] == (14, 1.0)  # cycle 14: 2 stalled, cycle 15: 0 -> mean 1.0

    # Warp duration conservation, strictly chronological non-overlapping, & after_instr annotation
    for wa in summary.warp_accounting:
        w_uuid = _child_by_name(tracks, warps_td.uuid, f"W{wa.warp_id}").uuid
        w_slices = slices[w_uuid]
        assert sum(dur for _, dur, _, cat, _ in w_slices if cat == "issue") == wa.issued
        assert sum(dur for _, dur, name, _, _ in w_slices if name == "ReadyWait") == wa.ready_wait
        assert sum(dur for _, dur, name, _, _ in w_slices if name == "Stalled") == wa.stalled

    w0_slices = slices[_child_by_name(tracks, warps_td.uuid, "W0").uuid]
    w0_issues = [s for s in w0_slices if s[3] == "issue"]
    assert [(name, ann["pc"], ann["lanes"]) for _, _, name, _, ann in w0_issues] == [
        ("ADD", "0x00000100", 4),
        ("LW", "0x00000104", 2),
    ]
    w0_stalls = [s for s in w0_slices if s[2] == "Stalled"]
    assert w0_stalls[0][4]["after_instr"] == "ADD"
    assert w0_stalls[1][4]["after_instr"] == "LW"

    # Hot Stalls uses clean names (no cycle suffix) and full Fire/Stall/Cancel states
    hot_ctrl_up = _child_by_name(tracks, hot_td.uuid, "IssuePlugin / ctrl_up")
    assert {name for _, _, name, _, _ in slices[hot_ctrl_up.uuid]} == {"Fire", "Stall", "Cancel"}
    hot_ctrl_link = _child_by_name(tracks, hot_td.uuid, "CtrlLink: IssuePlugin / ctrl_up")
    assert {name for _, _, name, _, _ in slices[hot_ctrl_link.uuid]} == {
        "Fire",
        "RootStall",
        "Backpressure",
        "Throw",
    }

    # Pipeline nested hierarchy: pure folder plugins (0 parent slices), child nodes show Fire/Stall/Cancel
    issue_td = _child_by_name(tracks, pipe_td.uuid, "IssuePlugin")
    sub_td = _child_by_name(tracks, issue_td.uuid, "SubPlugin")
    assert slices[issue_td.uuid] == []
    assert slices[sub_td.uuid] == []
    ctrl_dn_td = _child_by_name(tracks, sub_td.uuid, "ctrl_dn")
    assert {name for _, _, name, _, _ in slices[ctrl_dn_td.uuid]} == {"Fire", "Stall", "Cancel"}

    # 2. Auto-downgrade notice when detail_limit exceeded
    data_auto, notices_auto = build_pftrace(
        topo, [waves], options=TraceOptions(detail="auto", detail_limit=2)
    )
    assert len(notices_auto) == 1
    assert "skipped per-instruction trace details" in notices_auto[0]
    tracks_auto, slices_auto, _ = _parse_pftrace(data_auto)
    w0_auto_uuid = next(u for u, td in tracks_auto.items() if td.name == "W0")
    assert all(cat == "warp" for _, _, _, cat, _ in slices_auto[w0_auto_uuid])
    assert sum(dur for _, dur, name, _, _ in slices_auto[w0_auto_uuid] if name == "Issued") == 2

    # 3. Round-trip write_pftrace
    out_path = tmp_path / "mini.pftrace"
    write_pftrace(out_path, data)
    assert out_path.read_bytes() == data


def test_pftrace_non_contiguous_cycle_gap_and_multicore() -> None:
    core0 = make_mini_topology(core_id=0, core_path="cores_0")
    core1 = make_mini_topology(core_id=1, core_path="cores_1")
    topo = Topology(1, "YavgTop", "clk", "reset", (core0, core1))

    # Cycle gap: 10, 11, [reset 12..19 dropped], 20, 21 — all Fire(1)
    gap_cycles = [10, 11, 20, 21]
    gap_wf = wf_at([1, 1, 1, 1], gap_cycles, width=1)
    w_gap = CoreWaves(
        ref=gap_wf,
        window_start_cycle=10,
        window_end_cycle=22,
        total_sim_cycles=4,
        warp_status=None,
        nodes={
            "sel": NodeWaves(valid=gap_wf, ready=gap_wf, cancel=None, payloads={}),
        },
    )
    w_empty = CoreWaves(
        ref=wf_at([], [], width=1),
        window_start_cycle=0,
        window_end_cycle=0,
        total_sim_cycles=0,
        warp_status=None,
        nodes={},
    )

    data, notices = build_pftrace(topo, [w_gap, w_empty], options=TraceOptions(bin_cycles=2))
    assert notices == []
    tracks, slices, counters = _parse_pftrace(data)

    core0_td = _child_by_name(tracks, 0, "Core 0 (cores_0)")
    pipe_td = _child_by_name(tracks, core0_td.uuid, "Pipeline")
    sched_td = _child_by_name(tracks, pipe_td.uuid, "SchedulePlugin")
    sel_td = _child_by_name(tracks, sched_td.uuid, "sel")
    # Must split into two 2-cycle slices [10, 12) and [20, 22), NOT one 12-cycle slice
    assert [(ts, dur, name) for ts, dur, name, _, _ in slices[sel_td.uuid]] == [
        (10, 2, "Fire"),
        (20, 2, "Fire"),
    ]
    counters_td = _child_by_name(tracks, core0_td.uuid, "Counters")
    ipc_td = _child_by_name(tracks, counters_td.uuid, "Warp IPC")
    assert counters[ipc_td.uuid] == [(10, 1.0), (20, 1.0)]


def test_real_vector_add_pftrace_conservation(vector_add_case: Path) -> None:
    wave_path, topo_path = resolve_input_paths(vector_add_case)
    topo = load_topology(topo_path)
    waves = load_waves(wave_path, topo, window=WindowSpec(mode="kernel"))
    summary = analyze_core(topo.cores[0], waves[0])
    data, notices = build_pftrace(topo, waves)

    assert notices == []
    # _parse_pftrace strictly verifies TraceSorter ordering, max depth <= 1, and dur > 0!
    tracks, slices, _ = _parse_pftrace(data)
    core_td = _child_by_name(tracks, 0, "Core 0 (<top>)")
    warps_td = _child_by_name(tracks, core_td.uuid, "Warps")
    pipe_td = _child_by_name(tracks, core_td.uuid, "Pipeline")

    warp_children = {td.name: td for td in tracks.values() if td.parent_uuid == warps_td.uuid}
    for wa in summary.warp_accounting:
        w_name = f"W{wa.warp_id}"
        if wa.inactive == summary.total_cycles:
            assert w_name not in warp_children
            continue
        w_slices = slices[warp_children[w_name].uuid]
        assert sum(dur for _, dur, _, cat, _ in w_slices if cat == "issue") == wa.issued
        assert sum(dur for _, dur, name, _, _ in w_slices if name == "ReadyWait") == wa.ready_wait
        assert sum(dur for _, dur, name, _, _ in w_slices if name == "Stalled") == wa.stalled

    issue_td = _child_by_name(tracks, pipe_td.uuid, "IssuePlugin")
    issue_children = {td.name: td for td in tracks.values() if td.parent_uuid == issue_td.uuid}
    assert "scoreboard_0" in issue_children
    assert "DispatchPlugin" in issue_children
    assert "scoreboard_3" not in issue_children

    lsu_td = _child_by_name(tracks, pipe_td.uuid, "SimpleLoadStorePlugin")
    assert slices[lsu_td.uuid] == []
    reorder_td = _child_by_name(tracks, lsu_td.uuid, "reorderOutNode")
    assert sum(dur for _, dur, name, _, _ in slices[reorder_td.uuid] if name == "Stall") > 0
