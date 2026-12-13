# YAVG Profiler (`yavg-prof`)

Topology-driven performance profiler for YAVG GPGPU simulations.

Every `SimRunner` compile automatically exports `topology.json` (plugins, pipeline nodes/links, ISA masks, warp status signals) alongside the compiled Verilator model. `yavg-prof` reads `topology.json` + `.fst`/`.vcd` waveforms via `wavekit` without modifying RTL or hardcoding pipeline stages.

## Prerequisites

- [uv](https://docs.astral.sh/uv/) (Python 3.11+ environment is created and synced automatically on the first `uv run --frozen --project tools/profiler ...` call).

## Quick Start (via `Makefile`)

From the repository root:

```bash
# Profile a single kernel on YavgCore (prints text report and writes summary.json / report.html / trace.pftrace)
make profile-vectorAdd

# Profile all 5 kernels in one sbt run
make profile

# Profile on full SoC (YavgTop) or override analysis window
make profile-sharedMemoryReduction TARGET=top WINDOW=active
```

Outputs are written directly into the simulation case directory, e.g. `simWorkspace/YavgCore/vectorAdd/`:

| File | Description | How to View |
| --- | --- | --- |
| `wave.fst` | Whitelist-only waveform (`profileTap`, ~28× smaller than full FST) | GTKWave / Surfer |
| `summary.json` | Machine-readable metrics for regression diffing | `yavg-prof diff` |
| `report.html` | Interactive pipeline DAG stall heatmap (Scope × Macro/Micro drill-down) | Open directly in browser (or `python3 -m http.server`) |
| `trace.pftrace` | Native Perfetto protobuf timeline (Counters, Warps, Hot Stalls, Pipeline) | Drag into [ui.perfetto.dev](https://ui.perfetto.dev) |

## Manual Workflow

### 1. Capture a Profile-Only Waveform

```bash
# YavgCore (standalone core)
YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly yavg.test.CoreCases -- -z "vectorAdd kernel"'

# YavgTop (full SoC)
YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly yavg.top.TopCases -- -z "vectorAdd kernel"'
```

Environment variables (both can also be set per-runner in Scala via `SimRunner(..., waveFormat = Some("fst"), profileOnly = Some(true))`):

- `YAVG_WAVE`: `none` (default) | `fst` | `vcd`
- `YAVG_PROFILE_ONLY`: `0` (default, full RTL signals) | `1` (whitelist `profileTap` signals only via Verilator `.vlt`; ignored when `YAVG_WAVE=none`)

### 2. Analyze & Export Reports

```bash
# Terminal summary (kernel window: spans active threads > 1, skipping single-thread init/verify)
uv run --frozen --project tools/profiler yavg-prof analyze simWorkspace/YavgCore/vectorAdd --window kernel

# Explicit cycle range [start, end)
uv run --frozen --project tools/profiler yavg-prof analyze simWorkspace/YavgCore/vectorAdd --cycles 49089:52859

# Interactive HTML pipeline heatmap
uv run --frozen --project tools/profiler yavg-prof analyze simWorkspace/YavgCore/vectorAdd --window kernel --emit html -o report.html

# Native Perfetto trace
uv run --frozen --project tools/profiler yavg-prof analyze simWorkspace/YavgCore/vectorAdd --window kernel --emit pftrace -o trace.pftrace

# JSON summary for regression comparison
uv run --frozen --project tools/profiler yavg-prof analyze simWorkspace/YavgCore/vectorAdd --window kernel --emit json -o base.json
```

### 3. Regression Comparison (`diff`)

Compare two `summary.json` snapshots before and after an architectural change:

```bash
uv run --frozen --project tools/profiler yavg-prof diff base.json new.json
```

### Common `analyze` Options

| Option | Default | Description |
| --- | --- | --- |
| `--window {active,kernel,full}` | `active` | `active`: `activeWarps != 0`; `kernel`: active threads > 1; `full`: all post-reset cycles |
| `--cycles START:END` | — | Explicit half-open cycle window `[START, END)` (overrides `--window`) |
| `--emit {text,json,pftrace,html}` | `text` | Output format |
| `-o, --out PATH` | stdout | Output file path |
| `--topology PATH` | auto | Override `topology.json` path (auto-searches `<dir>/` and `<dir>/../`) |
| `--top-n N` | `15` | Number of hotspot PCs in text/json reports |
| `--trace-detail {auto,full,compact}` | `auto` | Per-instruction metadata density on Perfetto warp slices |

## Running Profiler Tests

```bash
uv run --frozen --project tools/profiler pytest tools/profiler/tests -v
```
