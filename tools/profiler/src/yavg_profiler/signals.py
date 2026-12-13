"""Shared waveform state, instruction decoding, and time-series primitives."""

from __future__ import annotations

from collections.abc import Iterator, Sequence
import numpy as np
from wavekit import Waveform

from yavg_profiler.loader import CoreWaves, NodeWaves
from yavg_profiler.topology import CoreTopology, IsaEntry, LinkInfo


def to_bit(wf: Waveform | None, default: Waveform) -> Waveform:
    if wf is None:
        return default
    return wf if wf.width == 1 else (wf != 0)


def count_lanes(mask_wf: Waveform, lanes: int) -> Waveform:
    """Count active lanes in the low `lanes` bits of `mask_wf`."""
    if lanes <= 0:
        return mask_wf != mask_wf
    hi = (min(lanes, mask_wf.width) if mask_wf.width else lanes) - 1
    return mask_wf[hi:0].countones()


def active_thread_count(
    active_warps: Waveform,
    active_threads: Sequence[Waveform],
    warp_num: int,
    lanes: int,
) -> Waveform | None:
    """Return total active threads across warps, or None if inputs are empty."""
    limit = min(len(active_threads), warp_num)
    if limit <= 0 or lanes <= 0:
        return None
    return sum(
        count_lanes(active_threads[wid], lanes) * active_warps[wid]
        for wid in range(limit)
    )


def node_fire(nw: NodeWaves, waves: CoreWaves) -> Waveform:
    if nw.valid is None:
        return waves.zeros
    v = to_bit(nw.valid, waves.zeros)
    r = to_bit(nw.ready, waves.ones)
    c = to_bit(nw.cancel, waves.zeros)
    return v & ~c & r


def node_state_waveforms(
    nw: NodeWaves,
    waves: CoreWaves,
) -> tuple[Waveform, Waveform, Waveform, Waveform]:
    """Return mutually exclusive (fire, stall, bubble, cancel) 1-bit Waveforms."""
    if nw.valid is None:
        return waves.zeros, waves.zeros, waves.ones, waves.zeros
    v = to_bit(nw.valid, waves.zeros)
    r = to_bit(nw.ready, waves.ones)
    c = to_bit(nw.cancel, waves.zeros)
    live = v & ~c
    return live & r, live & ~r, ~v, v & c


def warp_state_waveforms(
    active: Waveform,
    stalled_raw: Waveform,
    issued_raw: Waveform,
) -> tuple[Waveform, Waveform, Waveform, Waveform]:
    """Return mutually exclusive (inactive, issued, ready_wait, stalled) 1-bit Waveforms."""
    inactive = ~active
    issued = active & issued_raw
    not_issued = active & ~issued_raw
    stalled = not_issued & stalled_raw
    ready_wait = not_issued & ~stalled_raw
    return inactive, issued, ready_wait, stalled


def ctrl_link_state_waveforms(
    up_w: NodeWaves,
    dn_w: NodeWaves,
    waves: CoreWaves,
) -> tuple[Waveform, Waveform, Waveform, Waveform, Waveform]:
    """Return mutually exclusive (bubble, fire, backpressure, throw, halt) Waveforms."""
    up_v = to_bit(up_w.valid, waves.zeros)
    up_r = to_bit(up_w.ready, waves.ones)
    up_c = to_bit(up_w.cancel, waves.zeros)
    dn_v = to_bit(dn_w.valid, waves.zeros)
    dn_r = to_bit(dn_w.ready, waves.ones)
    dn_c = to_bit(dn_w.cancel, waves.zeros)

    bubble = ~up_v
    up_and_dn = up_v & dn_v
    up_no_dn = up_v & ~dn_v
    dn_live = up_and_dn & ~dn_c

    fire = dn_live & dn_r
    backpressure = dn_live & ~dn_r
    # Downstream cancel or SpinalHDL throwWhen (up.cancel=1 or up.ready=1 while dn.valid=0)
    throw = (up_and_dn & dn_c) | (up_no_dn & (up_r | up_c))
    halt = up_no_dn & ~up_r & ~up_c
    return bubble, fire, backpressure, throw, halt


MULTI_ENDPOINT_LINK_TYPES: frozenset[str] = frozenset(
    {"ForkLink", "DemuxLink", "JoinLink", "ArbiterLink", "MuxLink"}
)


def iter_ctrl_link_states(
    core: CoreTopology,
    waves: CoreWaves,
) -> Iterator[
    tuple[LinkInfo, str, str, tuple[Waveform, Waveform, Waveform, Waveform, Waveform]]
]:
    """Yield (link, up_id, down_id, state_waveforms) for each 1-to-1 CtrlLink."""
    for link in core.ctrl_links():
        if len(link.ups) != 1 or len(link.downs) != 1:
            continue
        up_id, down_id = link.ups[0], link.downs[0]
        up_w = waves.nodes.get(up_id)
        dn_w = waves.nodes.get(down_id)
        if up_w is None or dn_w is None or up_w.valid is None:
            continue
        yield link, up_id, down_id, ctrl_link_state_waveforms(up_w, dn_w, waves)


def fanout_link_attribution(
    up_w: NodeWaves,
    down_pairs: Sequence[tuple[str, NodeWaves]],
    waves: CoreWaves,
) -> tuple[int, int, list[tuple[str, int]]]:
    """Attribute upstream stall across downstream branches for ForkLink / DemuxLink.

    Returns (total_stall, branch_blocked_cycles, [(down_id, cycles), ...]).
    Uses `u_stall & dn_valid & ~dn_ready` so unselected Demux branches are excluded
    and Fork branches stalled with cancel/throwWhen are still accurately blamed.
    """
    _, u_stall, _, _ = node_state_waveforms(up_w, waves)
    total_stall = u_stall.sum()
    if total_stall == 0:
        return 0, 0, []

    any_blocked = waves.zeros
    causes: list[tuple[str, int]] = []
    for down_id, dn_w in down_pairs:
        dn_v = to_bit(dn_w.valid, waves.zeros)
        dn_r = to_bit(dn_w.ready, waves.ones)
        blk = u_stall & dn_v & ~dn_r
        cnt = blk.sum()
        if cnt > 0:
            causes.append((down_id, cnt))
            any_blocked = any_blocked | blk
    causes.sort(key=lambda kv: (-kv[1], kv[0]))
    return total_stall, any_blocked.sum(), causes


def join_link_attribution(
    up_id: str,
    up_pairs: Sequence[tuple[str, NodeWaves]],
    dn_w: NodeWaves,
    waves: CoreWaves,
) -> tuple[int, int, int, list[tuple[str, int]]]:
    """Attribute one upstream port's stall on a JoinLink.

    Returns (total_stall, sync_wait, backpressure, [(missing_peer_id, cycles), ...]).
    """
    up_w = dict(up_pairs)[up_id]
    _, u_stall, _, _ = node_state_waveforms(up_w, waves)
    total_stall = u_stall.sum()
    if total_stall == 0:
        return 0, 0, 0, []

    dn_v = to_bit(dn_w.valid, waves.zeros)
    dn_r = to_bit(dn_w.ready, waves.ones)
    sync_wait = u_stall & ~dn_v
    backpressure = u_stall & dn_v & ~dn_r

    causes: list[tuple[str, int]] = []
    if sync_wait.any():
        for peer_id, peer_w in up_pairs:
            if peer_id == up_id:
                continue
            peer_v = to_bit(peer_w.valid, waves.zeros)
            cnt = (sync_wait & ~peer_v).sum()
            if cnt > 0:
                causes.append((peer_id, cnt))
        causes.sort(key=lambda kv: (-kv[1], kv[0]))

    return total_stall, sync_wait.sum(), backpressure.sum(), causes


def arbiter_link_attribution(
    up_id: str,
    up_pairs: Sequence[tuple[str, NodeWaves]],
    dn_w: NodeWaves,
    waves: CoreWaves,
) -> tuple[int, int, int, int, list[tuple[str, int]]]:
    """Attribute one upstream port's stall on an ArbiterLink / MuxLink.

    Returns (total_stall, contention, backpressure, select_blocked, [(winner_id, cycles), ...]).
    """
    up_w = dict(up_pairs)[up_id]
    _, u_stall, _, _ = node_state_waveforms(up_w, waves)
    total_stall = u_stall.sum()
    if total_stall == 0:
        return 0, 0, 0, 0, []

    dn_fire, dn_stall, _, _ = node_state_waveforms(dn_w, waves)
    contention = u_stall & dn_fire
    backpressure = u_stall & dn_stall
    select_blocked = u_stall & ~dn_fire & ~dn_stall

    causes: list[tuple[str, int]] = []
    if contention.any():
        for peer_id, peer_w in up_pairs:
            if peer_id == up_id:
                continue
            peer_fire = node_fire(peer_w, waves)
            cnt = (contention & peer_fire).sum()
            if cnt > 0:
                causes.append((peer_id, cnt))
        causes.sort(key=lambda kv: (-kv[1], kv[0]))

    return (
        total_stall,
        contention.sum(),
        backpressure.sum(),
        select_blocked.sum(),
        causes,
    )


def decode_word(word: int, isa: Sequence[IsaEntry]) -> tuple[str, str]:
    for entry in isa:
        if (word & entry.mask) == entry.value:
            return entry.name, entry.unit
    return "UNKNOWN", "UNKNOWN"


def extract_fired_instructions(
    core: CoreTopology,
    waves: CoreWaves,
    instr_node_id: str | None = None,
) -> tuple[np.ndarray, np.ndarray, np.ndarray] | None:
    """Return (fired_pcs, fired_instrs, fired_lanes) arrays from the instruction node."""
    nid = instr_node_id
    if nid is None:
        instr_node = core.find_instr_node()
        nid = instr_node.id if instr_node is not None else None
    if nid is None or nid not in waves.nodes:
        return None

    nw = waves.nodes[nid]
    pc_wf = nw.payloads.get("pc")
    instr_wf = nw.payloads.get("instr")
    if pc_wf is None or instr_wf is None:
        return None

    fire = node_fire(nw, waves)
    fired_pcs = pc_wf.mask(fire).value
    fired_instrs = instr_wf.mask(fire).value
    if len(fired_instrs) == 0:
        return None

    tmask_wf = nw.payloads.get("threadMask")
    lanes = core.params.thread_num_per_warp
    if tmask_wf is not None and lanes > 0:
        fired_lanes = count_lanes(tmask_wf, lanes).mask(fire).value
    else:
        fired_lanes = np.full(len(fired_instrs), lanes, dtype=np.int64)
    return fired_pcs, fired_instrs, fired_lanes


def build_pc_table(
    core: CoreTopology,
    waves: CoreWaves,
) -> dict[int, tuple[str, str]]:
    """Map observed PC -> (instruction_name, execution_unit) from fired instructions."""
    extracted = extract_fired_instructions(core, waves)
    if extracted is None:
        return {}
    fired_pcs, fired_instrs, _ = extracted
    unique_pcs, first_idx = np.unique(fired_pcs, return_index=True)
    return {
        int(pc): decode_word(int(fired_instrs[int(idx)]), core.isa)
        for pc, idx in zip(unique_pcs, first_idx)
    }


def iter_rle_runs(state_wf: Waveform) -> Iterator[tuple[int, int, int]]:
    """Yield contiguous (start_cycle, end_cycle, value_code) runs, splitting on cycle gaps."""
    n = state_wf.len()
    if n == 0:
        return
    cycles = state_wf.cycle
    vals = state_wf.value
    if n == 1:
        yield int(cycles[0]), int(cycles[0]) + 1, int(vals[0])
        return

    breaks = np.flatnonzero((vals[1:] != vals[:-1]) | (cycles[1:] != cycles[:-1] + 1)) + 1
    starts = np.concatenate(([0], breaks))
    ends = np.concatenate((breaks, [n]))
    for s, e in zip(starts, ends):
        yield int(cycles[int(s)]), int(cycles[int(e) - 1]) + 1, int(vals[int(s)])


def iter_binned_counters(
    wf: Waveform,
    bin_cycles: int,
) -> Iterator[tuple[int, float]]:
    """Yield (bin_start_cycle, mean_value) samples aligned to each bin's start cycle."""
    n = wf.len()
    if n == 0:
        return
    cycles = wf.cycle
    vals = wf.value
    if bin_cycles <= 1:
        for ts, val in zip(cycles, vals):
            yield int(ts), float(val)
        return

    # Split first on any non-contiguous cycle gaps, then chunk into bin_cycles tumbling bins
    gap_splits = np.flatnonzero(cycles[1:] != cycles[:-1] + 1) + 1
    seg_starts = np.concatenate(([0], gap_splits))
    seg_ends = np.concatenate((gap_splits, [n]))
    for seg_s, seg_e in zip(seg_starts, seg_ends):
        for i in range(int(seg_s), int(seg_e), bin_cycles):
            j = min(i + bin_cycles, int(seg_e))
            yield int(cycles[i]), float(np.mean(vals[i:j]))
