"""Data models and loader for YAVG topology.json."""

from __future__ import annotations

from dataclasses import dataclass
import json
from pathlib import Path
from typing import Any


@dataclass(frozen=True)
class CoreParams:
    warp_num: int
    thread_num_per_warp: int
    xlen: int
    pc_width: int
    instr_width: int
    uuid_width: int


@dataclass(frozen=True)
class PluginInfo:
    name: str
    class_name: str
    parent: str | None
    head_nodes: tuple[str, ...]
    tail_nodes: tuple[str, ...]


@dataclass(frozen=True)
class NodeInfo:
    id: str
    owner: str | None
    valid: str | None
    ready: str | None
    cancel: str | None
    payloads: dict[str, str]


@dataclass(frozen=True)
class LinkInfo:
    link_type: str
    owner: str | None
    ups: tuple[str, ...]
    downs: tuple[str, ...]


@dataclass(frozen=True)
class WarpStatusInfo:
    active_warps: str | None
    stalled_warps: str | None
    warp_pcs: tuple[str, ...]
    active_threads: tuple[str, ...]


@dataclass(frozen=True)
class IsaEntry:
    name: str
    unit: str
    mask: int
    value: int


@dataclass(frozen=True)
class CoreTopology:
    core_id: int
    core_path: str
    params: CoreParams
    plugins: tuple[PluginInfo, ...]
    nodes: tuple[NodeInfo, ...]
    links: tuple[LinkInfo, ...]
    warp_status: WarpStatusInfo | None
    isa: tuple[IsaEntry, ...]

    def node_map(self) -> dict[str, NodeInfo]:
        return {n.id: n for n in self.nodes}

    def plugin_map(self) -> dict[str, PluginInfo]:
        return {p.name: p for p in self.plugins}

    def find_source_node(self) -> NodeInfo | None:
        """Find the root issue/schedule node (in-degree 0 node inside an entry plugin)."""
        down_nodes = {nid for link in self.links for nid in link.downs}
        entry_plugins = {p.name for p in self.plugins if not p.head_nodes and p.parent is None}
        for n in self.nodes:
            if n.owner in entry_plugins and n.id not in down_nodes and n.valid is not None:
                return n
        # Fallback: first tail node of an entry plugin
        nmap = self.node_map()
        for p in self.plugins:
            if p.name in entry_plugins and p.tail_nodes:
                return nmap.get(p.tail_nodes[0])
        return None

    def find_instr_node(self) -> NodeInfo | None:
        """Find the first node carrying both pc and instr payloads for dynamic disassembly."""
        for n in self.nodes:
            if "pc" in n.payloads and "instr" in n.payloads and n.valid is not None:
                return n
        return None

    def ctrl_links(self) -> list[LinkInfo]:
        return [link for link in self.links if link.link_type == "CtrlLink"]


@dataclass(frozen=True)
class Topology:
    version: int
    top: str
    clock: str
    reset: str | None
    cores: tuple[CoreTopology, ...]


def load_topology(path: Path) -> Topology:
    raw = json.loads(path.read_text(encoding="utf-8"))
    return _parse_topology(raw)


def resolve_input_paths(
    target: Path, topology_override: Path | None = None
) -> tuple[Path, Path]:
    """Resolve (fst_path, topology_path) from either a .fst file or a test-case directory."""
    if target.is_dir():
        fst_path = target / "wave.fst"
        if not fst_path.exists():
            fsts = sorted(target.glob("*.fst"))
            if len(fsts) == 1:
                fst_path = fsts[0]
            else:
                raise FileNotFoundError(
                    f"No wave.fst found in directory: {target}"
                )
    else:
        fst_path = target
        if not fst_path.exists():
            raise FileNotFoundError(f"Waveform file not found: {fst_path}")

    if topology_override is not None:
        if not topology_override.exists():
            raise FileNotFoundError(f"Topology file not found: {topology_override}")
        return fst_path, topology_override

    candidates = [
        fst_path.parent / "topology.json",
        fst_path.parent.parent / "topology.json",
    ]
    for cand in candidates:
        if cand.exists():
            return fst_path, cand

    tried = ", ".join(str(c) for c in candidates)
    raise FileNotFoundError(
        f"topology.json not found (tried: {tried}); pass --topology explicitly"
    )


def _parse_topology(raw: dict[str, Any]) -> Topology:
    return Topology(
        version=int(raw["version"]),
        top=str(raw["top"]),
        clock=str(raw["clock"]),
        reset=raw.get("reset"),
        cores=tuple(_parse_core(c) for c in raw["cores"]),
    )


def _parse_core(raw: dict[str, Any]) -> CoreTopology:
    p = raw["params"]
    params = CoreParams(
        warp_num=int(p["warpNum"]),
        thread_num_per_warp=int(p["threadNumPerWarp"]),
        xlen=int(p["xlen"]),
        pc_width=int(p["pcWidth"]),
        instr_width=int(p["instrWidth"]),
        uuid_width=int(p["uuidWidth"]),
    )
    plugins = tuple(
        PluginInfo(
            name=str(pl["name"]),
            class_name=str(pl["class"]),
            parent=pl.get("parent"),
            head_nodes=tuple(pl["headNodes"]),
            tail_nodes=tuple(pl["tailNodes"]),
        )
        for pl in raw["plugins"]
    )
    nodes = tuple(
        NodeInfo(
            id=str(n["id"]),
            owner=n.get("owner"),
            valid=n.get("valid"),
            ready=n.get("ready"),
            cancel=n.get("cancel"),
            payloads={str(k): str(v) for k, v in n.get("payloads", {}).items()},
        )
        for n in raw["nodes"]
    )
    links = tuple(
        LinkInfo(
            link_type=str(lk["type"]),
            owner=lk.get("owner"),
            ups=tuple(lk["ups"]),
            downs=tuple(lk["downs"]),
        )
        for lk in raw["links"]
    )
    ws_raw = raw.get("warpStatus")
    warp_status = (
        WarpStatusInfo(
            active_warps=ws_raw.get("activeWarps"),
            stalled_warps=ws_raw.get("stalledWarps"),
            warp_pcs=tuple(ws_raw.get("warpPCs", [])),
            active_threads=tuple(ws_raw.get("activeThreads", [])),
        )
        if ws_raw is not None
        else None
    )
    isa = tuple(
        IsaEntry(
            name=str(item["name"]),
            unit=str(item["unit"]),
            mask=int(item["mask"], 0),
            value=int(item["value"], 0),
        )
        for item in raw.get("isa", [])
    )
    return CoreTopology(
        core_id=int(raw["coreId"]),
        core_path=str(raw["corePath"]),
        params=params,
        plugins=plugins,
        nodes=nodes,
        links=links,
        warp_status=warp_status,
        isa=isa,
    )
