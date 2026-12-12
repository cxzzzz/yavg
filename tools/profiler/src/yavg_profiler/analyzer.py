"""Waveform-based performance analyzer for YAVG using wavekit and NumPy."""

from __future__ import annotations

from dataclasses import asdict, dataclass
from typing import Any
import numpy as np
from wavekit import Waveform

from yavg_profiler.loader import CoreWaves, NodeWaves
from yavg_profiler.topology import CoreTopology, IsaEntry, Topology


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
    fst_file: str
    topology_file: str
    window_mode: str
    cores: list[CoreSummary]

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


def analyze_profile(
    topology: Topology,
    core_waves_list: list[CoreWaves],
    *,
    fst_file: str,
    topology_file: str,
    window_mode: str = "active",
    top_n: int = 15,
) -> ProfileSummary:
    cores = [
        analyze_core(core, waves, top_n=top_n)
        for core, waves in zip(topology.cores, core_waves_list)
    ]
    return ProfileSummary(
        schema_version=1,
        top=topology.top,
        fst_file=fst_file,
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
    total_cycles = waves.total_cycles
    # Constant all-1 / all-0 1-bit waveforms aligned to waves.ref
    ones = waves.ref == waves.ref
    zeros = ~ones
    source_node = core.find_source_node()
    instr_node = core.find_instr_node()

    # 1. Global throughput & SIMT efficiency from source node
    warp_insts = 0
    thread_insts = 0
    src_fire = zeros
    src_warp_id: Waveform | None = None

    if source_node is not None and source_node.id in waves.nodes:
        sw = waves.nodes[source_node.id]
        src_fire = _node_fire(sw, ones, zeros)
        warp_insts = src_fire.sum()
        src_warp_id = sw.payloads.get("warpId")
        tmask = sw.payloads.get("threadMask")
        if tmask is not None:
            lanes = core.params.thread_num_per_warp
            thread_insts = tmask[lanes - 1 : 0].mask(src_fire).countones().sum()
        else:
            thread_insts = warp_insts * core.params.thread_num_per_warp

    warp_ipc = warp_insts / total_cycles if total_cycles > 0 else 0.0
    thread_ipc = thread_insts / total_cycles if total_cycles > 0 else 0.0
    max_thread_insts = warp_insts * core.params.thread_num_per_warp
    simt_efficiency = thread_insts / max_thread_insts if max_thread_insts > 0 else 0.0

    # 2. Warp cycle accounting (mutually exclusive 4 states summing strictly to total_cycles)
    warp_accounting = _compute_warp_accounting(
        core.params.warp_num, waves, src_fire, src_warp_id, zeros
    )

    # 3. Per-node stats
    node_stats = [
        _compute_node_stats(n.id, n.owner, waves.nodes[n.id], ones, zeros)
        for n in core.nodes
        if n.id in waves.nodes
    ]
    node_stat_map = {ns.id: ns for ns in node_stats}

    # 4. Per-plugin aggregated stats
    plugin_stats = _compute_plugin_stats(core, node_stat_map)

    # 5. CtrlLink 4-wire root-cause breakdown
    ctrl_link_stats = _compute_ctrl_link_stats(core, waves, ones, zeros)

    # 6. Instruction mix & Hotspot PCs from dynamic instruction stream
    unit_mix, instr_mix, hotspot_pcs = _compute_instruction_profile(
        core, waves, instr_node.id if instr_node else None, ones, zeros, top_n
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


def _bit(wf: Waveform | None, default: Waveform) -> Waveform:
    if wf is None:
        return default
    return wf if wf.width == 1 else (wf != 0)


def _node_fire(nw: NodeWaves, ones: Waveform, zeros: Waveform) -> Waveform:
    v = _bit(nw.valid, ones)
    r = _bit(nw.ready, ones)
    c = _bit(nw.cancel, zeros)
    return v & ~c & r


def _compute_warp_accounting(
    warp_num: int,
    waves: CoreWaves,
    src_fire: Waveform,
    src_warp_id: Waveform | None,
    zeros: Waveform,
) -> list[WarpAccounting]:
    ws = waves.warp_status
    if ws is None or ws.active_warps is None or ws.stalled_warps is None:
        return []

    aw = ws.active_warps
    sw = ws.stalled_warps
    results: list[WarpAccounting] = []
    for wid in range(warp_num):
        active = aw[wid]
        stalled_raw = sw[wid]
        issued_raw = (src_fire & (src_warp_id == wid)) if src_warp_id is not None else zeros

        inactive = ~active
        issued = active & issued_raw
        stalled = active & ~issued & stalled_raw
        ready_wait = active & ~issued & ~stalled_raw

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
    nw: NodeWaves,
    ones: Waveform,
    zeros: Waveform,
) -> NodeStats:
    v = _bit(nw.valid, ones)
    r = _bit(nw.ready, ones)
    c = _bit(nw.cancel, zeros)
    return NodeStats(
        id=node_id,
        owner=owner,
        fire=(v & ~c & r).sum(),
        stall=(v & ~c & ~r).sum(),
        bubble=(~v).sum(),
        cancel=(v & c).sum(),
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
    ones: Waveform,
    zeros: Waveform,
) -> list[CtrlLinkStats]:
    results: list[CtrlLinkStats] = []
    for link in core.ctrl_links():
        if len(link.ups) != 1 or len(link.downs) != 1:
            continue
        up_id, down_id = link.ups[0], link.downs[0]
        if up_id not in waves.nodes or down_id not in waves.nodes:
            continue
        up_w = waves.nodes[up_id]
        dn_w = waves.nodes[down_id]

        up_v = _bit(up_w.valid, ones)
        up_r = _bit(up_w.ready, ones)
        up_c = _bit(up_w.cancel, zeros)
        dn_v = _bit(dn_w.valid, ones)
        dn_r = _bit(dn_w.ready, ones)

        bubble = ~up_v
        fire = up_v & dn_v & dn_r
        backpressure = up_v & dn_v & ~dn_r
        # SpinalHDL throwWhen sets up.cancel=1 (usingReady=false) or up.ready=1 (usingReady=true)
        throw = up_v & ~dn_v & (up_r | up_c)
        root_stall = up_v & ~dn_v & ~up_r & ~up_c

        results.append(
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
        )
    return results


def _decode_word(word: int, isa: tuple[IsaEntry, ...]) -> tuple[str, str]:
    for entry in isa:
        if (word & entry.mask) == entry.value:
            return entry.name, entry.unit
    return "UNKNOWN", "UNKNOWN"


def _compute_instruction_profile(
    core: CoreTopology,
    waves: CoreWaves,
    instr_node_id: str | None,
    ones: Waveform,
    zeros: Waveform,
    top_n: int,
) -> tuple[list[UnitMixEntry], list[InstrMixEntry], list[HotspotPcEntry]]:
    if instr_node_id is None or instr_node_id not in waves.nodes:
        return [], [], []

    nw = waves.nodes[instr_node_id]
    pc_wf = nw.payloads.get("pc")
    instr_wf = nw.payloads.get("instr")
    if pc_wf is None or instr_wf is None:
        return [], [], []

    fire = _node_fire(nw, ones, zeros)
    fired_pcs = pc_wf.mask(fire).value
    fired_instrs = instr_wf.mask(fire).value
    total_fired = len(fired_instrs)
    if total_fired == 0:
        return [], [], []

    tmask_wf = nw.payloads.get("threadMask")
    lanes = core.params.thread_num_per_warp
    if tmask_wf is not None:
        fired_lanes = tmask_wf[lanes - 1 : 0].mask(fire).countones().value
    else:
        fired_lanes = np.full(total_fired, lanes, dtype=np.int64)

    # Decode unique 32-bit instruction words once
    unique_words, word_inv = np.unique(fired_instrs, return_inverse=True)
    decoded_unique = [_decode_word(int(w), core.isa) for w in unique_words]
    word_counts = np.bincount(word_inv)

    unit_totals: dict[str, int] = {}
    instr_totals: dict[tuple[str, str], int] = {}
    for (name, unit), cnt in zip(decoded_unique, word_counts):
        c = int(cnt)
        unit_totals[unit] = unit_totals.get(unit, 0) + c
        instr_totals[(name, unit)] = instr_totals.get((name, unit), 0) + c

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
        name, unit = decoded_unique[int(word_inv[int(first_idx[idx])])]
        avg_lanes = float(lane_sums[idx]) / cnt if cnt > 0 else 0.0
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
