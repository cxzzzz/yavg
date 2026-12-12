"""Terminal report rendering, summary.json export, and summary diffing."""

from __future__ import annotations

import json
from pathlib import Path
from typing import Any

from yavg_profiler.analyzer import CoreSummary, ProfileSummary


def write_summary_json(path: Path, summary: ProfileSummary) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        json.dumps(summary.to_dict(), indent=2) + "\n",
        encoding="utf-8",
    )


def format_terminal_report(summary: ProfileSummary, *, top_ctrl: int = 12) -> str:
    lines: list[str] = []
    lines.append(f"=== YAVG Profile Report ({summary.top}) ===")
    lines.append(f"Waveform : {summary.fst_file}")
    lines.append(f"Topology : {summary.topology_file}")
    lines.append(f"Mode     : {summary.window_mode}")

    for core in summary.cores:
        lines.append("")
        lines.append(_format_core(core, top_ctrl=top_ctrl))

    return "\n".join(lines) + "\n"


def _pct(num: int, den: int) -> float:
    return (100.0 * num / den) if den > 0 else 0.0


def _bar(values: list[tuple[str, float]], width: int = 24) -> str:
    chars: list[str] = []
    remaining = width
    for i, (ch, pct) in enumerate(values):
        if i == len(values) - 1:
            cnt = max(0, remaining)
        else:
            cnt = int(round(pct / 100.0 * width))
            cnt = min(cnt, remaining)
        chars.append(ch * cnt)
        remaining -= cnt
    return "".join(chars)


def _format_core(core: CoreSummary, *, top_ctrl: int) -> str:
    lines: list[str] = []
    path_label = core.core_path or "<top>"
    lines.append(
        f"--- Core {core.core_id} ({path_label}) "
        f"[warps={core.warp_num}, threads/warp={core.thread_num_per_warp}] ---"
    )
    lines.append(
        f"Window   : cycles [{core.window_start_cycle}, {core.window_end_cycle}) "
        f"= {core.total_cycles:,} cycles (sim total: {core.total_sim_cycles:,})"
    )
    lines.append(
        f"Summary  : warpInsts={core.warp_insts:,}  threadInsts={core.thread_insts:,}  "
        f"WarpIPC={core.warp_ipc:.4f}  ThreadIPC={core.thread_ipc:.4f}  "
        f"SIMT={core.simt_efficiency * 100:.1f}%"
    )

    # Warp cycle accounting
    if core.warp_accounting:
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

    # Top CtrlLinks by root_stall + backpressure
    if core.ctrl_link_stats:
        ranked = sorted(
            core.ctrl_link_stats,
            key=lambda c: (-(c.root_stall + c.backpressure), -c.fire, c.up_node),
        )
        active_ctrls = [c for c in ranked if (c.root_stall + c.backpressure + c.throw) > 0]
        shown = (active_ctrls or ranked)[:top_ctrl]
        lines.append("")
        lines.append("CtrlLink Stall Breakdown (top by RootStall + Backpressure):")
        lines.append(
            f"  {'Owner':<24} {'CtrlUpNode':<36} {'RootStl':>8} {'BackPr':>8} {'Throw':>8} {'Fire':>8}"
        )
        for c in shown:
            owner = c.owner or "<top>"
            lines.append(
                f"  {owner:<24} {c.up_node:<36} "
                f"{_pct(c.root_stall, core.total_cycles):7.1f}% "
                f"{_pct(c.backpressure, core.total_cycles):7.1f}% "
                f"{_pct(c.throw, core.total_cycles):7.1f}% "
                f"{_pct(c.fire, core.total_cycles):7.1f}%"
            )

    # Plugin overview (top-level + children indented)
    if core.plugin_stats:
        lines.append("")
        lines.append("Plugin Summary:")
        lines.append(
            f"  {'Plugin':<28} {'Class':<28} {'HeadFire':>9} {'TailFire':>9} {'MaxStall':>9}"
        )
        children: dict[str | None, list] = {}
        for ps in core.plugin_stats:
            children.setdefault(ps.parent, []).append(ps)

        def emit(parent: str | None, depth: int) -> None:
            for ps in children.get(parent, []):
                indent = "  " * depth
                label = f"{indent}{ps.name}"
                hf = f"{ps.head_fire:,}" if ps.head_fire is not None else "-"
                tf = f"{ps.tail_fire:,}" if ps.tail_fire is not None else "-"
                ms = f"{_pct(ps.max_node_stall, core.total_cycles):.1f}%"
                lines.append(
                    f"  {label:<28} {ps.class_name:<28} {hf:>9} {tf:>9} {ms:>9}"
                )
                emit(ps.name, depth + 1)

        emit(None, 0)

    # Unit Mix
    if core.unit_mix:
        lines.append("")
        lines.append("Execution Unit Mix:")
        lines.append(f"  {'Unit':<28} {'Count':>9} {'Share':>8}")
        for u in core.unit_mix:
            lines.append(f"  {u.unit:<28} {u.count:9,} {u.share_pct:7.1f}%")

    # Hotspot PCs
    if core.hotspot_pcs:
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

    return "\n".join(lines)


def format_diff(base_path: Path, new_path: Path) -> str:
    base = json.loads(base_path.read_text(encoding="utf-8"))
    new = json.loads(new_path.read_text(encoding="utf-8"))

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
    b_map = {c["up_node"]: c for c in bc.get("ctrl_link_stats", [])}
    n_map = {c["up_node"]: c for c in nc.get("ctrl_link_stats", [])}
    b_tot = bc["total_cycles"]
    n_tot = nc["total_cycles"]

    diffs: list[tuple[float, str, float, float]] = []
    for node_id in set(b_map) & set(n_map):
        bp = _pct(b_map[node_id]["root_stall"], b_tot)
        np_ = _pct(n_map[node_id]["root_stall"], n_tot)
        if abs(np_ - bp) >= 0.2:
            diffs.append((abs(np_ - bp), node_id, bp, np_))

    if diffs:
        lines.append("")
        lines.append("  CtrlLink RootStall changes (>= 0.2pp):")
        for _, node_id, bp, np_ in sorted(diffs, reverse=True)[:10]:
            lines.append(f"    {node_id:<36} {bp:5.1f}% -> {np_:5.1f}% ({np_ - bp:+.1f}pp)")
