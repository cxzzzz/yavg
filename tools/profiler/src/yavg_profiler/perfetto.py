"""Native Perfetto (.pftrace) protobuf exporter driven by Topology and wavekit."""

from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import Literal
from perfetto.protos.perfetto.trace import perfetto_trace_pb2 as pb
from perfetto.trace_builder.proto_builder import TraceProtoBuilder
from wavekit import Waveform

from yavg_profiler.loader import CoreWaves, NodeWaves
from yavg_profiler.signals import (
    active_thread_count,
    build_pc_table,
    count_lanes,
    iter_binned_counters,
    iter_ctrl_link_states,
    iter_rle_runs,
    node_fire,
    node_state_waveforms,
    warp_state_waveforms,
)
from yavg_profiler.topology import CoreTopology, NodeInfo, PluginInfo, Topology

TraceDetailMode = Literal["auto", "full", "compact"]

_EXPLICIT_ORDER = pb.TrackDescriptor.ChildTracksOrdering.EXPLICIT
_SLICE_BEGIN = pb.TrackEvent.TYPE_SLICE_BEGIN
_SLICE_END = pb.TrackEvent.TYPE_SLICE_END
_COUNTER_EVT = pb.TrackEvent.TYPE_COUNTER
_SEQ_CLEARED = pb.TracePacket.SEQ_INCREMENTAL_STATE_CLEARED

_WARP_LABELS: dict[int, str] = {
    1: "Issued",
    2: "ReadyWait",
    3: "Stalled",
}

_NODE_LABELS: dict[int, str] = {
    1: "Fire",
    2: "Stall",
    3: "Cancel",
}

_CTRL_LINK_LABELS: dict[int, str] = {
    1: "Fire",
    2: "RootStall",
    3: "Backpressure",
    4: "Throw",
}


@dataclass(frozen=True)
class TraceOptions:
    detail: TraceDetailMode = "auto"
    detail_limit: int = 50_000
    bin_cycles: int = 0  # 0 = auto (~200 samples across the window)
    top_stalls: int = 12

    def __post_init__(self) -> None:
        if self.detail_limit < 0:
            raise ValueError(f"detail_limit must be >= 0, got {self.detail_limit}")
        if self.bin_cycles < 0:
            raise ValueError(f"bin_cycles must be >= 0, got {self.bin_cycles}")
        if self.top_stalls < 0:
            raise ValueError(f"top_stalls must be >= 0, got {self.top_stalls}")


@dataclass(frozen=True)
class _NodeState:
    state: Waveform
    stall_cycles: int


@dataclass(frozen=True)
class _WarpWaves:
    warp_id: int
    issued: Waveform
    ready_wait: Waveform
    stalled: Waveform


class _TraceWriter:
    """Thin helper around Perfetto TraceProtoBuilder for hierarchical tracks."""

    def __init__(self) -> None:
        self._builder = TraceProtoBuilder()
        self._next_uuid = 1
        self._child_ranks: defaultdict[int, int] = defaultdict(int)
        self._started_seqs: set[int] = set()

    def add_track(
        self,
        name: str,
        *,
        parent_uuid: int | None = None,
        description: str | None = None,
        explicit_children: bool = False,
        counter_unit: str | None = None,
    ) -> int:
        uuid = self._next_uuid
        self._next_uuid += 1

        rank_key = parent_uuid if parent_uuid is not None else 0
        rank = self._child_ranks[rank_key]
        self._child_ranks[rank_key] = rank + 1

        pkt = self._builder.add_packet()
        td = pkt.track_descriptor
        td.uuid = uuid
        td.name = name
        td.sibling_order_rank = rank
        if parent_uuid is not None:
            td.parent_uuid = parent_uuid
        if description:
            td.description = description
        if explicit_children:
            td.child_ordering = _EXPLICIT_ORDER
        if counter_unit is not None:
            td.counter.unit_name = counter_unit
        return uuid

    def _new_event_packet(self, track_uuid: int, ts: int) -> pb.TracePacket:
        pkt = self._builder.add_packet()
        pkt.timestamp = ts
        pkt.trusted_packet_sequence_id = track_uuid
        if track_uuid not in self._started_seqs:
            self._started_seqs.add(track_uuid)
            pkt.sequence_flags = _SEQ_CLEARED
        return pkt

    def emit_counter(
        self,
        track_uuid: int,
        wf: Waveform,
        *,
        bin_cycles: int,
    ) -> None:
        for ts, val in iter_binned_counters(wf, bin_cycles):
            pkt = self._new_event_packet(track_uuid, ts)
            ev = pkt.track_event
            ev.type = _COUNTER_EVT
            ev.track_uuid = track_uuid
            ev.double_counter_value = round(val, 4)

    def emit_slice(
        self,
        track_uuid: int,
        *,
        start: int,
        end: int,
        name: str,
        category: str,
        annotations: dict[str, str | int] | None = None,
    ) -> None:
        if end <= start:
            return
        begin_pkt = self._new_event_packet(track_uuid, start)
        bev = begin_pkt.track_event
        bev.type = _SLICE_BEGIN
        bev.track_uuid = track_uuid
        bev.name = name
        bev.categories.append(category)
        if annotations:
            for key, val in annotations.items():
                ann = bev.debug_annotations.add()
                ann.name = key
                if isinstance(val, int):
                    ann.int_value = val
                else:
                    ann.string_value = val

        end_pkt = self._new_event_packet(track_uuid, end)
        eev = end_pkt.track_event
        eev.type = _SLICE_END
        eev.track_uuid = track_uuid

    def emit_rle_slices(
        self,
        track_uuid: int,
        state_wf: Waveform,
        *,
        labels: dict[int, str],
        category: str,
    ) -> None:
        for start, end, code in iter_rle_runs(state_wf):
            if code == 0:
                continue
            self.emit_slice(
                track_uuid,
                start=start,
                end=end,
                name=labels[code],
                category=category,
            )

    def serialize(self) -> bytes:
        return self._builder.serialize()


def build_pftrace(
    topology: Topology,
    core_waves_list: list[CoreWaves],
    *,
    options: TraceOptions = TraceOptions(),
) -> tuple[bytes, list[str]]:
    """Build native Perfetto protobuf bytes (1 ns == 1 cycle) and advisory notices."""
    writer = _TraceWriter()
    notices: list[str] = []
    emitted_any = False

    for core, waves in zip(topology.cores, core_waves_list, strict=True):
        if waves.total_cycles > 0:
            emitted_any = True
            _append_core(writer, notices, core, waves, options)

    if not emitted_any:
        notices.append("All cores had 0 cycles in the selected window; trace is empty.")

    return writer.serialize(), notices


def write_pftrace(path: Path, data: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)


def _short_node_name(node_id: str, owner: str | None) -> str:
    if owner:
        for prefix in (f"{owner}_logic_", f"{owner}_pre_", f"{owner}_"):
            if node_id.startswith(prefix) and len(node_id) > len(prefix):
                return node_id[len(prefix) :]
    return node_id


def _compute_warp_waves(
    core: CoreTopology,
    waves: CoreWaves,
    src_fire: Waveform,
    src_nw: NodeWaves | None,
) -> list[_WarpWaves]:
    ws = waves.warp_status
    if ws is None or ws.active_warps is None or ws.stalled_warps is None:
        return []

    aw = ws.active_warps
    sw = ws.stalled_warps
    src_warp_id = src_nw.payloads.get("warpId") if src_nw is not None else None
    result: list[_WarpWaves] = []
    for wid in range(core.params.warp_num):
        active = aw[wid]
        if not active.any():
            continue
        issued_raw = (
            (src_fire & (src_warp_id == wid)) if src_warp_id is not None else waves.zeros
        )
        _, issued, ready_wait, stalled = warp_state_waveforms(
            active, sw[wid], issued_raw
        )
        result.append(_WarpWaves(wid, issued, ready_wait, stalled))
    return result


def _append_core(
    writer: _TraceWriter,
    notices: list[str],
    core: CoreTopology,
    waves: CoreWaves,
    options: TraceOptions,
) -> None:
    core_uuid = writer.add_track(
        f"Core {core.core_id} ({core.core_path or '<top>'})",
        explicit_children=True,
        description=(
            f"warps={core.params.warp_num}, "
            f"threads/warp={core.params.thread_num_per_warp}, "
            f"window=[{waves.window_start_cycle}, {waves.window_end_cycle})"
        ),
    )

    source_node = core.find_source_node()
    src_nw = waves.nodes.get(source_node.id) if source_node is not None else None
    src_fire = node_fire(src_nw, waves) if src_nw is not None else waves.zeros

    bin_cycles = (
        options.bin_cycles
        if options.bin_cycles > 0
        else max(1, waves.total_cycles // 200)
    )

    warp_waves = _compute_warp_waves(core, waves, src_fire, src_nw)

    node_states: dict[str, _NodeState] = {}
    for n in core.nodes:
        nw = waves.nodes.get(n.id)
        if nw is None or nw.valid is None:
            continue
        fire, stall, _, cancel = node_state_waveforms(nw, waves)
        state = fire + stall * 2 + cancel * 3
        if state.any():
            node_states[n.id] = _NodeState(state=state, stall_cycles=stall.sum())

    _emit_counters(
        writer,
        core,
        waves,
        src_nw,
        src_fire,
        warp_waves,
        parent_uuid=core_uuid,
        bin_cycles=bin_cycles,
    )
    _emit_warps(
        writer,
        notices,
        core,
        waves,
        src_nw,
        src_fire,
        warp_waves,
        parent_uuid=core_uuid,
        options=options,
    )
    _emit_hot_stalls(
        writer,
        core,
        waves,
        node_states,
        parent_uuid=core_uuid,
        top_stalls=options.top_stalls,
    )
    _emit_pipeline_tree(
        writer,
        core,
        node_states,
        parent_uuid=core_uuid,
    )


def _emit_counters(
    writer: _TraceWriter,
    core: CoreTopology,
    waves: CoreWaves,
    src_nw: NodeWaves | None,
    src_fire: Waveform,
    warp_waves: list[_WarpWaves],
    *,
    parent_uuid: int,
    bin_cycles: int,
) -> None:
    group_uuid = writer.add_track(
        "Counters",
        parent_uuid=parent_uuid,
        explicit_children=True,
        description=f"Binned averages (bin={bin_cycles} cycles)",
    )
    lanes = core.params.thread_num_per_warp

    def add_counter(name: str, unit: str, wf: Waveform) -> None:
        tid = writer.add_track(name, parent_uuid=group_uuid, counter_unit=unit)
        writer.emit_counter(tid, wf, bin_cycles=bin_cycles)

    add_counter("Warp IPC", "IPC", src_fire)
    if lanes > 0:
        if src_nw is not None and "threadMask" in src_nw.payloads:
            fired_lanes = count_lanes(src_nw.payloads["threadMask"], lanes) * src_fire
        else:
            fired_lanes = src_fire * lanes
        add_counter("Thread IPC", "IPC", fired_lanes)

    ws = waves.warp_status
    if ws is None:
        return
    if ws.active_warps is not None and core.params.warp_num > 0:
        add_counter(
            "Active Warps",
            "warps",
            count_lanes(ws.active_warps, core.params.warp_num),
        )
    if ws.stalled_warps is not None:
        effective_stalled = (
            sum(ww.stalled for ww in warp_waves) if warp_waves else waves.zeros
        )
        add_counter("Stalled Warps", "warps", effective_stalled)
    if ws.active_warps is not None and ws.active_threads:
        total_threads = active_thread_count(
            ws.active_warps, ws.active_threads, core.params.warp_num, lanes
        )
        if total_threads is not None:
            add_counter("Active Threads", "threads", total_threads)


def _emit_warps(
    writer: _TraceWriter,
    notices: list[str],
    core: CoreTopology,
    waves: CoreWaves,
    src_nw: NodeWaves | None,
    src_fire: Waveform,
    warp_waves: list[_WarpWaves],
    *,
    parent_uuid: int,
    options: TraceOptions,
) -> None:
    if not warp_waves:
        return

    group_uuid = writer.add_track(
        "Warps",
        parent_uuid=parent_uuid,
        explicit_children=True,
    )

    src_pc = src_nw.payloads.get("pc") if src_nw is not None else None
    src_tmask = src_nw.payloads.get("threadMask") if src_nw is not None else None
    lanes = core.params.thread_num_per_warp

    if options.detail == "full":
        use_detail = True
    elif options.detail == "compact":
        use_detail = False
    else:
        total_issued = src_fire.sum()
        use_detail = total_issued <= options.detail_limit
        if not use_detail:
            notices.append(
                f"Core {core.core_id}: skipped per-instruction trace details "
                f"({total_issued:,} > {options.detail_limit:,}); "
                "use full trace detail mode to force."
            )

    if use_detail and src_pc is None:
        notices.append(
            f"Core {core.core_id}: source node has no pc signal; "
            "falling back to compact warp slices."
        )

    emit_detail = use_detail and src_pc is not None
    pc_table = build_pc_table(core, waves) if emit_detail else {}

    for ww in warp_waves:
        warp_uuid = writer.add_track(f"W{ww.warp_id}", parent_uuid=group_uuid)
        state_wf = ww.issued + ww.ready_wait * 2 + ww.stalled * 3

        if not emit_detail or src_pc is None:
            writer.emit_rle_slices(
                warp_uuid, state_wf, labels=_WARP_LABELS, category="warp"
            )
            continue

        # Single chronological pass over state_wf ensures END(t) always precedes BEGIN(t)
        fired_pcs = src_pc.mask(ww.issued)
        fired_pc_cycles = fired_pcs.cycle
        fired_pc_vals = fired_pcs.value
        fired_lanes = (
            count_lanes(src_tmask, lanes).mask(ww.issued).value
            if (src_tmask is not None and lanes > 0)
            else None
        )
        issue_idx = 0
        last_instr: tuple[str, str] | None = None

        for start, end, code in iter_rle_runs(state_wf):
            if code == 0:
                last_instr = None
                continue
            if code == 1:
                for ts in range(start, end):
                    pc_int = int(fired_pc_vals[issue_idx])
                    lanes_val = (
                        int(fired_lanes[issue_idx]) if fired_lanes is not None else None
                    )
                    assert int(fired_pc_cycles[issue_idx]) == ts
                    issue_idx += 1

                    instr_name, unit = pc_table.get(pc_int, ("Issued", "UNKNOWN"))
                    pc_hex = f"0x{pc_int:08x}"
                    ann: dict[str, str | int] = {"pc": pc_hex, "unit": unit}
                    if lanes_val is not None:
                        ann["lanes"] = lanes_val
                    writer.emit_slice(
                        warp_uuid,
                        start=ts,
                        end=ts + 1,
                        name=instr_name,
                        category="issue",
                        annotations=ann,
                    )
                    last_instr = (instr_name, pc_hex)
            elif code == 2:
                writer.emit_slice(
                    warp_uuid,
                    start=start,
                    end=end,
                    name="ReadyWait",
                    category="warp",
                )
            else:
                stall_ann = (
                    {"after_instr": last_instr[0], "after_pc": last_instr[1]}
                    if last_instr is not None
                    else None
                )
                writer.emit_slice(
                    warp_uuid,
                    start=start,
                    end=end,
                    name="Stalled",
                    category="warp",
                    annotations=stall_ann,
                )


def _emit_hot_stalls(
    writer: _TraceWriter,
    core: CoreTopology,
    waves: CoreWaves,
    node_states: dict[str, _NodeState],
    *,
    parent_uuid: int,
    top_stalls: int,
) -> None:
    if top_stalls <= 0:
        return

    node_map = core.node_map()
    stalled_nodes = [
        (ns.stall_cycles, nid, ns.state)
        for nid, ns in node_states.items()
        if ns.stall_cycles > 0
    ]
    stalled_nodes.sort(key=lambda item: (-item[0], item[1]))
    top_nodes = stalled_nodes[:top_stalls]

    stalled_ctrls: list[tuple[int, str, str, Waveform]] = []
    for link, up_id, _, (_, fire, backpressure, throw, root_stall) in (
        iter_ctrl_link_states(core, waves)
    ):
        stall_cnt = root_stall.sum() + backpressure.sum()
        if stall_cnt > 0:
            ctrl_state = fire + root_stall * 2 + backpressure * 3 + throw * 4
            stalled_ctrls.append((stall_cnt, link.owner or "top", up_id, ctrl_state))
    stalled_ctrls.sort(key=lambda item: (-item[0], item[2]))
    top_ctrls = stalled_ctrls[:top_stalls]

    if not top_nodes and not top_ctrls:
        return

    group_uuid = writer.add_track(
        "Hot Stalls",
        parent_uuid=parent_uuid,
        explicit_children=True,
        description="Top stalled pipeline nodes (Fire/Stall/Cancel) and blocked CtrlLinks",
    )

    for stall_cnt, nid, state_wf in top_nodes:
        owner = node_map[nid].owner
        short = _short_node_name(nid, owner)
        label = f"{owner} / {short}" if owner else short
        tid = writer.add_track(
            label,
            parent_uuid=group_uuid,
            description=f"Node: {nid} (stall={stall_cnt} cycles)",
        )
        writer.emit_rle_slices(tid, state_wf, labels=_NODE_LABELS, category="hot_stall")

    for cnt, owner, up_id, ctrl_state in top_ctrls:
        short = _short_node_name(up_id, owner)
        tid = writer.add_track(
            f"CtrlLink: {owner} / {short}",
            parent_uuid=group_uuid,
            description=f"CtrlLink up node: {up_id} (root_stall+backpressure={cnt} cycles)",
        )
        writer.emit_rle_slices(
            tid, ctrl_state, labels=_CTRL_LINK_LABELS, category="ctrl_stall"
        )


def _emit_pipeline_tree(
    writer: _TraceWriter,
    core: CoreTopology,
    node_states: dict[str, _NodeState],
    *,
    parent_uuid: int,
) -> None:
    plugin_names = {pl.name for pl in core.plugins}
    children_of: defaultdict[str | None, list[PluginInfo]] = defaultdict(list)
    for pl in core.plugins:
        parent = pl.parent if pl.parent in plugin_names else None
        children_of[parent].append(pl)

    nodes_of: defaultdict[str | None, list[NodeInfo]] = defaultdict(list)
    for n in core.nodes:
        if n.id in node_states:
            owner = n.owner if n.owner in plugin_names else None
            nodes_of[owner].append(n)

    active_cache: dict[str, bool] = {}
    visiting: set[str] = set()

    def is_subtree_active(pl_name: str) -> bool:
        cached = active_cache.get(pl_name)
        if cached is not None:
            return cached
        if pl_name in visiting:
            return False
        visiting.add(pl_name)
        active = bool(nodes_of.get(pl_name)) or any(
            is_subtree_active(child.name) for child in children_of.get(pl_name, [])
        )
        visiting.remove(pl_name)
        active_cache[pl_name] = active
        return active

    top_plugins = [pl for pl in children_of.get(None, []) if is_subtree_active(pl.name)]
    orphan_nodes = nodes_of.get(None, [])
    if not top_plugins and not orphan_nodes:
        return

    pipeline_uuid = writer.add_track(
        "Pipeline",
        parent_uuid=parent_uuid,
        explicit_children=True,
        description="Pipeline plugin hierarchy; expand any plugin to inspect its active nodes (Fire/Stall/Cancel)",
    )

    def emit_node(node: NodeInfo, p_uuid: int, owner: str | None) -> None:
        ns = node_states[node.id]
        n_uuid = writer.add_track(
            _short_node_name(node.id, owner),
            parent_uuid=p_uuid,
            description=f"Node: {node.id} (stall={ns.stall_cycles} cyc)",
        )
        writer.emit_rle_slices(n_uuid, ns.state, labels=_NODE_LABELS, category="node")

    emitted_plugins: set[str] = set()

    def emit_plugin(pl: PluginInfo, p_uuid: int) -> None:
        if pl.name in emitted_plugins:
            return
        emitted_plugins.add(pl.name)
        pl_uuid = writer.add_track(
            pl.name,
            parent_uuid=p_uuid,
            description=pl.class_name,
            explicit_children=True,
        )
        for n in nodes_of.get(pl.name, []):
            emit_node(n, pl_uuid, pl.name)
        for child in children_of.get(pl.name, []):
            if is_subtree_active(child.name):
                emit_plugin(child, pl_uuid)

    for pl in top_plugins:
        emit_plugin(pl, pipeline_uuid)
    for n in orphan_nodes:
        emit_node(n, pipeline_uuid, None)
