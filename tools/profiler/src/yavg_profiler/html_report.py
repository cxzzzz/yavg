"""Self-contained interactive HTML pipeline DAG report renderer."""

from __future__ import annotations

from dataclasses import asdict
from importlib import resources
import json
from pathlib import Path
from typing import Any

from yavg_profiler.analyzer import ProfileSummary
from yavg_profiler.topology import Topology

_DATA_PLACEHOLDER = "__YAVG_REPORT_DATA__"


def _safe_json_for_script(obj: Any) -> str:
    """Serialize JSON safely for embedding inside an HTML <script> tag."""
    raw = json.dumps(obj, separators=(",", ":"))
    return (
        raw.replace("</", "<\\/")
        .replace("\u2028", "\\u2028")
        .replace("\u2029", "\\u2029")
    )


def _load_template() -> str:
    return (
        resources.files("yavg_profiler")
        .joinpath("assets/report.html")
        .read_text(encoding="utf-8")
    )


def render_html_report(topology: Topology, summary: ProfileSummary) -> str:
    """Render a standalone interactive HTML pipeline heatmap report."""
    payload = {
        "topology": asdict(topology),
        "summary": summary.to_dict(),
    }
    template = _load_template()
    if _DATA_PLACEHOLDER not in template:
        raise RuntimeError(
            f"HTML report template missing placeholder {_DATA_PLACEHOLDER!r}"
        )
    return template.replace(_DATA_PLACEHOLDER, _safe_json_for_script(payload), 1)


def write_html_report(path: Path, topology: Topology, summary: ProfileSummary) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(render_html_report(topology, summary), encoding="utf-8")
