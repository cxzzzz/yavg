"""Unit and end-to-end tests for interactive HTML DAG report generation."""

from __future__ import annotations

import json
from pathlib import Path
import re

from conftest import make_mini_topology, make_mini_waves
from yavg_profiler.analyzer import analyze_profile
from yavg_profiler.cli import main as cli_main
from yavg_profiler.html_report import render_html_report, write_html_report
from yavg_profiler.topology import Topology


def _extract_embedded_json(html: str) -> dict:
    m = re.search(
        r'<script id="yavg-data" type="application/json">(.*?)</script>',
        html,
        re.DOTALL,
    )
    assert m is not None, "Embedded yavg-data script tag not found"
    return json.loads(m.group(1))


def test_html_report_embedding_escaping_and_multicore(tmp_path: Path) -> None:
    c0 = make_mini_topology(core_id=0, core_path="cores_0")
    c1 = make_mini_topology(core_id=1, core_path="cores_1")
    # Include '</script>' inside top name to verify safe script-tag escaping
    topo = Topology(1, "Yavg</script>Top", "clk", "reset", (c0, c1))
    w0 = make_mini_waves()
    w1 = make_mini_waves()
    summary = analyze_profile(
        topo,
        [w0, w1],
        wave_file="sim/wave.fst",
        topology_file="sim/topology.json",
        window_mode="kernel",
    )

    html = render_html_report(topo, summary)
    assert "__YAVG_REPORT_DATA__" not in html
    assert "Yavg<\\/script>Top" in html

    data = _extract_embedded_json(html)
    assert data["topology"]["top"] == "Yavg</script>Top"
    assert len(data["topology"]["cores"]) == 2
    assert len(data["summary"]["cores"]) == 2

    out = tmp_path / "report.html"
    write_html_report(out, topo, summary)
    assert out.read_text(encoding="utf-8") == html


def test_cli_emit_html_real_vector_add(
    vector_add_case: Path, tmp_path: Path
) -> None:
    out = tmp_path / "vectorAdd.html"
    rc = cli_main(
        [
            "analyze",
            str(vector_add_case),
            "--window",
            "kernel",
            "--emit",
            "html",
            "-o",
            str(out),
        ]
    )
    assert rc == 0
    html = out.read_text(encoding="utf-8")
    data = _extract_embedded_json(html)
    assert data["topology"]["top"] == "YavgCore"
    assert data["summary"]["cores"][0]["warp_insts"] > 0
    topo_plugins = data["topology"]["cores"][0]["plugins"]
    assert len(topo_plugins) > 0
    assert len(topo_plugins) == len(data["summary"]["cores"][0]["plugin_stats"])
