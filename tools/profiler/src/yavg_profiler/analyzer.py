"""Waveform-based performance analyzer for YAVG using wavekit and NumPy."""

from __future__ import annotations

from collections import Counter
from dataclasses import asdict, dataclass
from typing import Any
import numpy as np
from wavekit import Waveform

from yavg_profiler.loader import CoreWaves
from yavg_profiler.signals import (
    count_lanes,
    decode_word,
    extract_fired_instructions,
    iter_ctrl_link_states,
    node_fire,
    node_state_waveforms,
    warp_state_waveforms,
)
from yavg_profiler.topology import CoreTopology, Topology

SUPPORTED_SUMMARY_VERSION = 1


@dataclass(frozen=True)
class WarpAccounting:
    warp_id: int
    inactive: int
    issued: int
    ready_wait: int
    stalled: int


@dataclass(frozen=True)
class NodeStats:
    id: str
    owner: str | None
    fire: int
    stall: int
    bubble: int
    cancel: int


@dataclass(frozen=True)
class PluginStats:
    name: str
    class_name: str
    parent: str | None
    head_fire: int | None
    tail_fire: int | None
    max_node_stall: int
    max_node_stall_id: str | None


@dataclass(frozen=True)
class CtrlLinkStats:
    owner: str | None
    up_node: str
    down_node: str
    fire: int
    root_stall: int
    backpressure: int
    throw: int
    bubble: int


@dataclass(frozen=True)
class UnitMixEntry:
    unit: str
    count: int
    share_pct: float


@dataclass(frozen=True)
class InstrMixEntry:
    name: str
    unit: str
    count: int
    share_pct: float


@dataclass(frozen=True)
class HotspotPcEntry:
    pc: str
    instr: str
    unit: str
    count: int
    share_pct: float
    avg_lanes: float


@dataclass(frozen=True)
class CoreSummary:
    core_id: int
    core_path: str
    warp_num: int
    thread_num_per_warp: int
    total_cycles: int
    total_sim_cycles: int
    window_start_cycle: int
    window_end_cycle: int
    source_node: str | None
    instr_node: str | None
    warp_insts: int
    thread_insts: int
    warp_ipc: float
    thread_ipc: float
    simt_efficiency: float
    warp_accounting: list[WarpAccounting]
    node_stats: list[NodeStats]
    plugin_stats: list[PluginStats]
    ctrl_link_stats: list[CtrlLinkStats]
    unit_mix: list[UnitMixEntry]
    instr_mix: list[InstrMixEntry]
    hotspot_pcs: list[HotspotPcEntry]


@dataclass(frozen=True)
class ProfileSummary:
    schema_version: int
    top: str
    wave_file: str
    topology_file: str
    window_mode: str
    cores: list[CoreSummary]

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


def analyze_profile(
    topology: Topology,
    core_waves_list: list[CoreWaves],
    *,
    wave_file: str,
    topology_file: str,
    window_mode: str = "active",
    top_n: int = 15,
) -> ProfileSummary:
    if top_n < 0:
        raise ValueError(f"top_n must be >= 0, got {top_n}")
    cores = [
        analyze_core(core, waves, top_n=top_n)
        for core, waves in zip(topology.cores, core_waves_list, strict=True)
    ]
    return ProfileSummary(
        schema_version=SUPPORTED_SUMMARY_VERSION,
        top=topology.top,
        wave_file=wave_file,
        topology_file=topology_file,
        window_mode=window_mode,
        cores=cores,
    )


def analyze_core(
    core: CoreTopology,
    waves: CoreWaves,
    *,
    top_n: int = 15,
) -> CoreSummary:
    if top_n < 0:
        raise ValueError(f"top_n must be >= 0, got {top_n}")

    total_cycles = waves.total_cycles
    source_node = core.find_source_node()
    instr_node = core.find_instr_node()

    # 1. Global throughput & SIMT efficiency from source node
    warp_insts = 0
    thread_insts = 0
    src_fire = waves.zeros
    src_warp_id: Waveform | None = None

    if source_node is not None and source_node.id in waves.nodes:
        sw = waves.nodes[source_node.id]
        src_fire = node_fire(sw, waves)
        warp_insts = src_fire.sum()
        src_warp_id = sw.payloads.get("warpId")
        tmask = sw.payloads.get("threadMask")
        if tmask is not None and core.params.thread_num_per_warp > 0:
            thread_insts = (
                count_lanes(tmask, core.params.thread_num_per_warp).mask(src_fire).sum()
            )
        else:
            thread_insts = warp_insts * core.params.thread_num_per_warp

    warp_ipc = warp_insts / total_cycles if total_cycles > 0 else 0.0
    thread_ipc = thread_insts / total_cycles if total_cycles > 0 else 0.0
    max_thread_insts = warp_insts * core.params.thread_num_per_warp
    simt_efficiency = thread_insts / max_thread_insts if max_thread_insts > 0 else 0.0

    # 2. Warp cycle accounting (mutually exclusive 4 states summing strictly to total_cycles)
    warp_accounting = _compute_warp_accounting(
        core.params.warp_num, waves, src_fire, src_warp_id
    )

    # 3. Per-node stats
    node_stats = [
        _compute_node_stats(n.id, n.owner, waves)
        for n in core.nodes
        if n.id in waves.nodes
    ]
    node_stat_map = {ns.id: ns for ns in node_stats}

    # 4. Per-plugin aggregated stats
    plugin_stats = _compute_plugin_stats(core, node_stat_map)

    # 5. CtrlLink 5-state root-cause breakdown
    ctrl_link_stats = _compute_ctrl_link_stats(core, waves)

    # 6. Instruction mix & Hotspot PCs from dynamic instruction stream
    unit_mix, instr_mix, hotspot_pcs = _compute_instruction_profile(
        core, waves, instr_node.id if instr_node else None, top_n
    )

    return CoreSummary(
        core_id=core.core_id,
        core_path=core.core_path,
        warp_num=core.params.warp_num,
        thread_num_per_warp=core.params.thread_num_per_warp,
        total_cycles=total_cycles,
        total_sim_cycles=waves.total_sim_cycles,
        window_start_cycle=waves.window_start_cycle,
        window_end_cycle=waves.window_end_cycle,
        source_node=source_node.id if source_node else None,
        instr_node=instr_node.id if instr_node else None,
        warp_insts=warp_insts,
        thread_insts=thread_insts,
        warp_ipc=round(warp_ipc, 6),
        thread_ipc=round(thread_ipc, 6),
        simt_efficiency=round(simt_efficiency, 6),
        warp_accounting=warp_accounting,
        node_stats=node_stats,
        plugin_stats=plugin_stats,
        ctrl_link_stats=ctrl_link_stats,
        unit_mix=unit_mix,
        instr_mix=instr_mix,
        hotspot_pcs=hotspot_pcs,
    )


def _compute_warp_accounting(
    warp_num: int,
    waves: CoreWaves,
    src_fire: Waveform,
    src_warp_id: Waveform | None,
) -> list[WarpAccounting]:
    ws = waves.warp_status
    if ws is None or ws.active_warps is None or ws.stalled_warps is None:
        return []

    aw = ws.active_warps
    sw = ws.stalled_warps
    results: list[WarpAccounting] = []
    for wid in range(warp_num):
        issued_raw = (
            (src_fire & (src_warp_id == wid)) if src_warp_id is not None else waves.zeros
        )
        inactive, issued, ready_wait, stalled = warp_state_waveforms(
            aw[wid], sw[wid], issued_raw
        )
        results.append(
            WarpAccounting(
                warp_id=wid,
                inactive=inactive.sum(),
                issued=issued.sum(),
                ready_wait=ready_wait.sum(),
                stalled=stalled.sum(),
            )
        )
    return results


def _compute_node_stats(
    node_id: str,
    owner: str | None,
    waves: CoreWaves,
) -> NodeStats:
    fire, stall, bubble, cancel = node_state_waveforms(waves.nodes[node_id], waves)
    return NodeStats(
        id=node_id,
        owner=owner,
        fire=fire.sum(),
        stall=stall.sum(),
        bubble=bubble.sum(),
        cancel=cancel.sum(),
    )


def _compute_plugin_stats(
    core: CoreTopology,
    node_stat_map: dict[str, NodeStats],
) -> list[PluginStats]:
    nodes_by_owner: dict[str, list[NodeStats]] = {}
    for ns in node_stat_map.values():
        if ns.owner is not None:
            nodes_by_owner.setdefault(ns.owner, []).append(ns)

    results: list[PluginStats] = []
    for pl in core.plugins:
        head_fire = (
            sum(node_stat_map[nid].fire for nid in pl.head_nodes if nid in node_stat_map)
            if pl.head_nodes
            else None
        )
        tail_fire = (
            sum(node_stat_map[nid].fire for nid in pl.tail_nodes if nid in node_stat_map)
            if pl.tail_nodes
            else None
        )
        owned = nodes_by_owner.get(pl.name, [])
        if owned:
            worst = max(owned, key=lambda x: x.stall)
            max_stall = worst.stall
            max_stall_id = worst.id if worst.stall > 0 else None
        else:
            max_stall = 0
            max_stall_id = None

        results.append(
            PluginStats(
                name=pl.name,
                class_name=pl.class_name,
                parent=pl.parent,
                head_fire=head_fire,
                tail_fire=tail_fire,
                max_node_stall=max_stall,
                max_node_stall_id=max_stall_id,
            )
        )
    return results


def _compute_ctrl_link_stats(
    core: CoreTopology,
    waves: CoreWaves,
) -> list[CtrlLinkStats]:
    return [
        CtrlLinkStats(
            owner=link.owner,
            up_node=up_id,
            down_node=down_id,
            fire=fire.sum(),
            root_stall=root_stall.sum(),
            backpressure=backpressure.sum(),
            throw=throw.sum(),
            bubble=bubble.sum(),
        )
        for link, up_id, down_id, (bubble, fire, backpressure, throw, root_stall) in (
            iter_ctrl_link_states(core, waves)
        )
    ]


def _compute_instruction_profile(
    core: CoreTopology,
    waves: CoreWaves,
    instr_node_id: str | None,
    top_n: int,
) -> tuple[list[UnitMixEntry], list[InstrMixEntry], list[HotspotPcEntry]]:
    extracted = extract_fired_instructions(core, waves, instr_node_id)
    if extracted is None:
        return [], [], []

    fired_pcs, fired_instrs, fired_lanes = extracted
    total_fired = len(fired_instrs)

    # Decode unique 32-bit instruction words once
    unique_words, word_inv = np.unique(fired_instrs, return_inverse=True)
    decoded_unique = [decode_word(int(w), core.isa) for w in unique_words]
    word_counts = np.bincount(word_inv)

    unit_totals: Counter[str] = Counter()
    instr_totals: Counter[tuple[str, str]] = Counter()
    for (name, unit), cnt in zip(decoded_unique, word_counts):
        c = int(cnt)
        unit_totals[unit] += c
        instr_totals[(name, unit)] += c

    unit_mix = [
        UnitMixEntry(unit=u, count=c, share_pct=round(100.0 * c / total_fired, 2))
        for u, c in sorted(unit_totals.items(), key=lambda kv: (-kv[1], kv[0]))
    ]
    instr_mix = [
        InstrMixEntry(
            name=name,
            unit=unit,
            count=c,
            share_pct=round(100.0 * c / total_fired, 2),
        )
        for (name, unit), c in sorted(
            instr_totals.items(), key=lambda kv: (-kv[1], kv[0])
        )
    ]

    if top_n == 0:
        return unit_mix, instr_mix, []

    # Hotspot PCs
    unique_pcs, first_idx, pc_inv, pc_counts = np.unique(
        fired_pcs, return_index=True, return_inverse=True, return_counts=True
    )
    lane_sums = np.bincount(pc_inv, weights=fired_lanes)
    order = np.argsort(-pc_counts, kind="stable")[:top_n]

    hotspots: list[HotspotPcEntry] = []
    for idx in order:
        pc_val = int(unique_pcs[idx])
        cnt = int(pc_counts[idx])
        name, unit = decoded_unique[word_inv[first_idx[idx]]]
        avg_lanes = float(lane_sums[idx]) / cnt
        hotspots.append(
            HotspotPcEntry(
                pc=f"0x{pc_val:08x}",
                instr=name,
                unit=unit,
                count=cnt,
                share_pct=round(100.0 * cnt / total_fired, 2),
                avg_lanes=round(avg_lanes, 2),
            )
        )

    return unit_mix, instr_mix, hotspots
