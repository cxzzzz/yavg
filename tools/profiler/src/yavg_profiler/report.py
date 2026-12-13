"""Terminal report rendering, summary.json export, and summary diffing."""

from __future__ import annotations

from collections import defaultdict
import json
from pathlib import Path
from typing import Any

from yavg_profiler.analyzer import (
    SUPPORTED_SUMMARY_VERSION,
    CoreSummary,
    PluginStats,
    ProfileSummary,
)


def format_summary_json(summary: ProfileSummary) -> str:
    return json.dumps(summary.to_dict(), indent=2) + "\n"


def write_summary_json(path: Path, summary: ProfileSummary) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(format_summary_json(summary), encoding="utf-8")


def format_terminal_report(summary: ProfileSummary, *, top_ctrl: int = 12) -> str:
    lines: list[str] = [
        f"=== YAVG Profile Report ({summary.top}) ===",
        f"Waveform : {summary.wave_file}",
        f"Topology : {summary.topology_file}",
        f"Mode     : {summary.window_mode}",
    ]
    for core in summary.cores:
        lines.append("")
        lines.append(_format_core(core, top_ctrl=top_ctrl))
    return "\n".join(lines) + "\n"


def _pct(num: int, den: int) -> float:
    return (100.0 * num / den) if den > 0 else 0.0


def _bar(values: list[tuple[str, float]], width: int = 24) -> str:
    if sum(pct for _, pct in values) == 0.0:
        return " " * width
    chars: list[str] = []
    remaining = width
    for i, (ch, pct) in enumerate(values):
        if i == len(values) - 1:
            cnt = max(0, remaining)
        else:
            cnt = min(round(pct / 100.0 * width), remaining)
        chars.append(ch * cnt)
        remaining -= cnt
    return "".join(chars)


def _format_core(core: CoreSummary, *, top_ctrl: int) -> str:
    path_label = core.core_path or "<top>"
    lines: list[str] = [
        (
            f"--- Core {core.core_id} ({path_label}) "
            f"[warps={core.warp_num}, threads/warp={core.thread_num_per_warp}] ---"
        ),
        (
            f"Window   : cycles [{core.window_start_cycle}, {core.window_end_cycle}) "
            f"= {core.total_cycles:,} cycles (sim total: {core.total_sim_cycles:,})"
        ),
        (
            f"Summary  : warpInsts={core.warp_insts:,}  threadInsts={core.thread_insts:,}  "
            f"WarpIPC={core.warp_ipc:.4f}  ThreadIPC={core.thread_ipc:.4f}  "
            f"SIMT={core.simt_efficiency * 100:.1f}%"
        ),
    ]
    _append_warp_accounting(lines, core)
    _append_ctrl_link_breakdown(lines, core, top_ctrl=top_ctrl)
    _append_multi_link_attribution(lines, core, top_links=top_ctrl)
    _append_plugin_summary(lines, core)
    _append_unit_mix(lines, core)
    _append_hotspot_pcs(lines, core)
    return "\n".join(lines)


def _append_warp_accounting(lines: list[str], core: CoreSummary) -> None:
    if not core.warp_accounting:
        return
    lines.append("")
    lines.append("Warp Cycle Accounting (#=Issued +=ReadyWait -=Stalled .=Inactive):")
    lines.append(
        f"  {'Warp':<6} {'Issued':>12} {'ReadyWait':>12} {'Stalled':>12} {'Inactive':>12}  Bar"
    )
    for wa in core.warp_accounting:
        p_iss = _pct(wa.issued, core.total_cycles)
        p_rdy = _pct(wa.ready_wait, core.total_cycles)
        p_stl = _pct(wa.stalled, core.total_cycles)
        p_ina = _pct(wa.inactive, core.total_cycles)
        bar = _bar([("#", p_iss), ("+", p_rdy), ("-", p_stl), (".", p_ina)])
        lines.append(
            f"  W{wa.warp_id:<5} {p_iss:5.1f}%({wa.issued:5d}) "
            f"{p_rdy:5.1f}%({wa.ready_wait:5d}) "
            f"{p_stl:5.1f}%({wa.stalled:5d}) "
            f"{p_ina:5.1f}%({wa.inactive:5d})  [{bar}]"
        )


def _append_ctrl_link_breakdown(
    lines: list[str], core: CoreSummary, *, top_ctrl: int
) -> None:
    if not core.ctrl_link_stats or top_ctrl <= 0:
        return
    ranked = sorted(
        core.ctrl_link_stats,
        key=lambda c: (-(c.halt + c.backpressure), -c.fire, c.up_node),
    )
    active_ctrls = [c for c in ranked if (c.halt + c.backpressure + c.throw) > 0]
    shown = (active_ctrls or ranked)[:top_ctrl]
    lines.append("")
    lines.append("CtrlLink Stall Breakdown (top by Halt + Backpressure):")
    lines.append(
        f"  {'Owner':<24} {'CtrlUpNode':<36} {'Halt':>8} {'BackPr':>8} {'Throw':>8} {'Fire':>8}"
    )
    for c in shown:
        owner = c.owner or "<top>"
        lines.append(
            f"  {owner:<24} {c.up_node:<36} "
            f"{_pct(c.halt, core.total_cycles):7.1f}% "
            f"{_pct(c.backpressure, core.total_cycles):7.1f}% "
            f"{_pct(c.throw, core.total_cycles):7.1f}% "
            f"{_pct(c.fire, core.total_cycles):7.1f}%"
        )


def _short_label(node_id: str, owner: str | None) -> str:
    if owner:
        for prefix in (f"{owner}_logic_", f"{owner}_pre_", f"{owner}_"):
            if node_id.startswith(prefix) and len(node_id) > len(prefix):
                return node_id[len(prefix) :]
    return node_id


def _append_multi_link_attribution(
    lines: list[str], core: CoreSummary, *, top_links: int
) -> None:
    if not core.multi_link_stats or top_links <= 0:
        return
    rows = [
        (port.stall, ml, port)
        for ml in core.multi_link_stats
        for port in ml.ports
        if port.stall > 0
    ]
    if not rows:
        return
    rows.sort(key=lambda item: (-item[0], item[1].link_type, item[2].node))

    lines.append("")
    lines.append("Multi-Endpoint Link Stall Attribution (Fork / Demux / Join / Arbiter / Mux):")
    lines.append(
        f"  {'Type':<12} {'Owner':<22} {'StalledPort':<26} {'Stall':>12}  Breakdown"
    )
    for stall, ml, port in rows[:top_links]:
        owner = ml.owner or "<top>"
        port_lbl = _short_label(port.node, ml.owner)
        parts: list[str] = []
        cause_str = ", ".join(
            f"{_short_label(c.node, ml.owner)}:{c.cycles}" for c in port.causes[:3]
        )
        if ml.link_type in ("ForkLink", "DemuxLink"):
            if cause_str:
                parts.append(f"blocked_by [{cause_str}]")
        elif ml.link_type == "JoinLink":
            if port.primary > 0:
                suffix = f" (waiting_for {cause_str})" if cause_str else ""
                parts.append(f"SyncWait {port.primary}{suffix}")
            if port.backpressure > 0:
                parts.append(f"BackPr {port.backpressure}")
        else:  # ArbiterLink / MuxLink
            if port.primary > 0:
                suffix = f" (lost_to {cause_str})" if cause_str else ""
                parts.append(f"Contention {port.primary}{suffix}")
            if port.backpressure > 0:
                parts.append(f"BackPr {port.backpressure}")
            if port.select_blocked > 0:
                parts.append(f"SelectBlk {port.select_blocked}")
        breakdown = ", ".join(parts) if parts else "-"
        lines.append(
            f"  {ml.link_type:<12} {owner:<22} {port_lbl:<26} "
            f"{_pct(stall, core.total_cycles):5.1f}%({stall:4d})  {breakdown}"
        )


def _append_plugin_summary(lines: list[str], core: CoreSummary) -> None:
    if not core.plugin_stats:
        return
    lines.append("")
    lines.append("Plugin Summary:")
    lines.append(
        f"  {'Plugin':<28} {'Class':<28} {'HeadFire':>9} {'TailFire':>9} {'MaxStall':>9}"
    )
    plugin_names = {ps.name for ps in core.plugin_stats}
    children: defaultdict[str | None, list[PluginStats]] = defaultdict(list)
    for ps in core.plugin_stats:
        parent = ps.parent if ps.parent in plugin_names else None
        children[parent].append(ps)

    visited: set[str] = set()

    def emit(parent: str | None, depth: int) -> None:
        for ps in children.get(parent, []):
            if ps.name in visited:
                continue
            visited.add(ps.name)
            label = f"{'  ' * depth}{ps.name}"
            hf = f"{ps.head_fire:,}" if ps.head_fire is not None else "-"
            tf = f"{ps.tail_fire:,}" if ps.tail_fire is not None else "-"
            ms = f"{_pct(ps.max_node_stall, core.total_cycles):.1f}%"
            lines.append(
                f"  {label:<28} {ps.class_name:<28} {hf:>9} {tf:>9} {ms:>9}"
            )
            emit(ps.name, depth + 1)

    emit(None, 0)


def _append_unit_mix(lines: list[str], core: CoreSummary) -> None:
    if not core.unit_mix:
        return
    lines.append("")
    lines.append("Execution Unit Mix:")
    lines.append(f"  {'Unit':<28} {'Count':>9} {'Share':>8}")
    for u in core.unit_mix:
        lines.append(f"  {u.unit:<28} {u.count:9,} {u.share_pct:7.1f}%")


def _append_hotspot_pcs(lines: list[str], core: CoreSummary) -> None:
    if not core.hotspot_pcs:
        return
    lines.append("")
    lines.append(f"Top-{len(core.hotspot_pcs)} Hotspot PCs:")
    lines.append(
        f"  {'PC':<12} {'Instr':<10} {'Unit':<24} {'Count':>8} {'Share':>7} {'AvgLanes':>9}"
    )
    for h in core.hotspot_pcs:
        lines.append(
            f"  {h.pc:<12} {h.instr:<10} {h.unit:<24} "
            f"{h.count:8,} {h.share_pct:6.1f}% "
            f"{h.avg_lanes:5.2f}/{core.thread_num_per_warp}"
        )


def _load_summary_json(path: Path) -> dict[str, Any]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    ver = raw.get("schema_version")
    if ver != SUPPORTED_SUMMARY_VERSION:
        raise ValueError(
            f"Unsupported summary.json schema_version {ver!r} in {path} "
            f"(expected {SUPPORTED_SUMMARY_VERSION})"
        )
    return raw


def format_diff(base_path: Path, new_path: Path) -> str:
    base = _load_summary_json(base_path)
    new = _load_summary_json(new_path)

    lines: list[str] = [
        "=== YAVG Profile Diff ===",
        f"Base : {base_path}",
        f"New  : {new_path}",
    ]

    base_cores = {c["core_id"]: c for c in base["cores"]}
    new_cores = {c["core_id"]: c for c in new["cores"]}

    for cid in sorted(set(base_cores) | set(new_cores)):
        bc = base_cores.get(cid)
        nc = new_cores.get(cid)
        if bc is None or nc is None:
            lines.append(f"\n--- Core {cid}: only present in one summary ---")
            continue

        lines.append(f"\n--- Core {cid} ---")
        lines.append(f"  {'Metric':<20} {'Base':>12} {'New':>12} {'Delta':>14}")
        metrics: list[tuple[str, float, float, str]] = [
            ("total_cycles", bc["total_cycles"], nc["total_cycles"], "int"),
            ("warp_insts", bc["warp_insts"], nc["warp_insts"], "int"),
            ("thread_insts", bc["thread_insts"], nc["thread_insts"], "int"),
            ("warp_ipc", bc["warp_ipc"], nc["warp_ipc"], "float"),
            ("thread_ipc", bc["thread_ipc"], nc["thread_ipc"], "float"),
            ("simt_efficiency", bc["simt_efficiency"] * 100, nc["simt_efficiency"] * 100, "pct"),
        ]
        for label, bv, nv, fmt in metrics:
            delta = nv - bv
            rel = (100.0 * delta / bv) if bv != 0 else 0.0
            if fmt == "int":
                b_s, n_s = f"{int(bv):,}", f"{int(nv):,}"
                d_s = f"{int(delta):+,} ({rel:+.1f}%)"
            elif fmt == "pct":
                b_s, n_s = f"{bv:.1f}%", f"{nv:.1f}%"
                d_s = f"{delta:+.1f}pp"
            else:
                b_s, n_s = f"{bv:.4f}", f"{nv:.4f}"
                d_s = f"{delta:+.4f} ({rel:+.1f}%)"
            lines.append(f"  {label:<20} {b_s:>12} {n_s:>12} {d_s:>14}")

        _append_ctrl_diff(lines, bc, nc)

    return "\n".join(lines) + "\n"


def _append_ctrl_diff(
    lines: list[str], bc: dict[str, Any], nc: dict[str, Any]
) -> None:
    b_map = {(c["up_node"], c["down_node"]): c for c in bc.get("ctrl_link_stats", [])}
    n_map = {(c["up_node"], c["down_node"]): c for c in nc.get("ctrl_link_stats", [])}
    b_tot = bc["total_cycles"]
    n_tot = nc["total_cycles"]

    diffs: list[tuple[float, str, float, float]] = []
    for key in set(b_map) & set(n_map):
        base_pct = _pct(b_map[key]["halt"], b_tot)
        new_pct = _pct(n_map[key]["halt"], n_tot)
        if abs(new_pct - base_pct) >= 0.2:
            diffs.append((abs(new_pct - base_pct), key[0], base_pct, new_pct))

    if diffs:
        lines.append("")
        lines.append("  CtrlLink Halt changes (>= 0.2pp):")
        for _, node_id, base_pct, new_pct in sorted(diffs, reverse=True)[:10]:
            lines.append(
                f"    {node_id:<36} {base_pct:5.1f}% -> {new_pct:5.1f}% ({new_pct - base_pct:+.1f}pp)"
            )
