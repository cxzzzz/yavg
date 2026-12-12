"""Wavekit waveform loader driven by Topology signal paths."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Literal
import wavekit
from wavekit import Reader, Scope, Signal, Waveform

from yavg_profiler.topology import CoreTopology, Topology

WindowMode = Literal["active", "kernel", "full", "cycles"]


@dataclass(frozen=True)
class WindowSpec:
    mode: WindowMode = "active"
    start_cycle: int | None = None
    end_cycle: int | None = None

    def label(self) -> str:
        if self.mode == "cycles":
            return f"cycles:{self.start_cycle}:{self.end_cycle}"
        return self.mode


@dataclass
class NodeWaves:
    valid: Waveform | None
    ready: Waveform | None
    cancel: Waveform | None
    payloads: dict[str, Waveform]


@dataclass
class WarpStatusWaves:
    active_warps: Waveform | None
    stalled_warps: Waveform | None


@dataclass
class CoreWaves:
    ref: Waveform
    window_start_cycle: int
    window_end_cycle: int
    total_sim_cycles: int
    nodes: dict[str, NodeWaves]
    warp_status: WarpStatusWaves | None

    @property
    def total_cycles(self) -> int:
        return self.ref.len()


def load_waves(
    fst_path: Path,
    topology: Topology,
    *,
    window: WindowSpec = WindowSpec(),
) -> list[CoreWaves]:
    """Load cycle-aligned Waveform objects for all cores in `topology`."""
    with wavekit.open(str(fst_path)) as reader:
        top_scope = _detect_top_scope(reader, topology)
        clk_sig = top_scope[topology.clock]
        rst_sig = top_scope[topology.reset] if topology.reset else None

        return [
            _load_core(
                reader,
                top_scope=top_scope,
                clk_sig=clk_sig,
                rst_sig=rst_sig,
                core=core,
                window=window,
            )
            for core in topology.cores
        ]


def _detect_top_scope(reader: Reader, topology: Topology) -> Scope:
    probe_rel = next(
        (n.valid for core in topology.cores for n in core.nodes if n.valid is not None),
        None,
    )
    for scope_path in (f"TOP.{topology.top}", "TOP", topology.top):
        try:
            scope = reader.get_scope(scope_path)
            _ = scope[topology.clock]
            if probe_rel is not None:
                _ = scope[probe_rel]
            return scope
        except Exception:
            continue

    tops = [s.full_name for s in reader.top_scopes]
    raise RuntimeError(
        f"Could not locate top scope (clock='{topology.clock}') in waveform; "
        f"top scopes: {tops}"
    )


def _select_window(
    reader: Reader,
    *,
    top_scope: Scope,
    clk_sig: Signal,
    rst_kwargs: dict[str, object],
    core: CoreTopology,
    window: WindowSpec,
) -> tuple[int | None, int | None, int]:
    """Return (start_cycle, end_cycle, total_sim_cycles)."""
    with reader.clock_domain(clk_sig, **rst_kwargs):
        ws = core.warp_status
        aw = (
            top_scope[ws.active_warps].w
            if ws is not None and ws.active_warps is not None
            else None
        )
        base_cycles = aw.cycle if aw is not None else clk_sig.w.cycle
        total_sim_cycles = len(base_cycles)

        if window.mode == "cycles":
            if window.start_cycle is None or window.end_cycle is None:
                raise ValueError("cycles window requires both start_cycle and end_cycle")
            if window.start_cycle < 0 or window.end_cycle <= window.start_cycle:
                raise ValueError(
                    f"Invalid cycle range [{window.start_cycle}, {window.end_cycle})"
                )
            end_c = (
                min(window.end_cycle, int(base_cycles[-1]) + 1)
                if total_sim_cycles > 0
                else window.end_cycle
            )
            return window.start_cycle, end_c, total_sim_cycles

        if window.mode == "kernel" and ws is not None and aw is not None and ws.active_threads:
            lanes = core.params.thread_num_per_warp
            total_threads = sum(
                top_scope[rel][lanes - 1 : 0].w.countones() * aw[wid]
                for wid, rel in enumerate(ws.active_threads)
            )
            kernel_cycles = total_threads.mask(total_threads > 1).cycle
            if len(kernel_cycles) > 0:
                return int(kernel_cycles[0]), int(kernel_cycles[-1]) + 1, total_sim_cycles

        if window.mode in ("active", "kernel") and aw is not None:
            active_cycles = aw.mask(aw != 0).cycle
            if len(active_cycles) > 0:
                return int(active_cycles[0]), int(active_cycles[-1]) + 1, total_sim_cycles

        return None, None, total_sim_cycles


def _load_core(
    reader: Reader,
    *,
    top_scope: Scope,
    clk_sig: Signal,
    rst_sig: Signal | None,
    core: CoreTopology,
    window: WindowSpec,
) -> CoreWaves:
    rst_kwargs: dict[str, object] = (
        {"reset": rst_sig, "reset_active_level": "high"} if rst_sig is not None else {}
    )
    start_cycle, end_cycle, total_sim_cycles = _select_window(
        reader,
        top_scope=top_scope,
        clk_sig=clk_sig,
        rst_kwargs=rst_kwargs,
        core=core,
        window=window,
    )

    cd_kwargs: dict[str, object] = dict(rst_kwargs)
    if start_cycle is not None and end_cycle is not None:
        cd_kwargs["start_cycle"] = start_cycle
        cd_kwargs["end_cycle"] = end_cycle

    source_node = core.find_source_node()
    instr_node = core.find_instr_node()
    source_id = source_node.id if source_node else None
    instr_id = instr_node.id if instr_node else None

    with reader.clock_domain(clk_sig, **cd_kwargs):
        ref_wf: Waveform | None = None

        def read_sig(rel_path: str | None) -> Waveform | None:
            nonlocal ref_wf
            if rel_path is None:
                return None
            wf = top_scope[rel_path].w
            if ref_wf is None:
                ref_wf = wf
            return wf

        warp_status = (
            WarpStatusWaves(
                active_warps=read_sig(core.warp_status.active_warps),
                stalled_warps=read_sig(core.warp_status.stalled_warps),
            )
            if core.warp_status is not None
            else None
        )

        node_waves: dict[str, NodeWaves] = {}
        for n in core.nodes:
            needed_payloads: set[str] = set()
            if n.id == source_id:
                needed_payloads.update(("warpId", "threadMask"))
            if n.id == instr_id:
                needed_payloads.update(("pc", "instr", "threadMask"))

            node_waves[n.id] = NodeWaves(
                valid=read_sig(n.valid),
                ready=read_sig(n.ready),
                cancel=read_sig(n.cancel),
                payloads={
                    key: top_scope[n.payloads[key]].w
                    for key in needed_payloads
                    if key in n.payloads
                },
            )

        if ref_wf is None:
            ref_wf = clk_sig.w

    win_start = int(ref_wf.cycle[0]) if ref_wf.len() > 0 else 0
    win_end = int(ref_wf.cycle[-1]) + 1 if ref_wf.len() > 0 else 0

    return CoreWaves(
        ref=ref_wf,
        window_start_cycle=win_start,
        window_end_cycle=win_end,
        total_sim_cycles=total_sim_cycles,
        nodes=node_waves,
        warp_status=warp_status,
    )
