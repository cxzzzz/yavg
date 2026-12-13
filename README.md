# YAVG — Yet Another Vortex GPGPU

[中文文档](README_ZH.md)

YAVG is an experimental GPGPU project based on [SpinalHDL](https://spinalhdl.github.io/SpinalDoc-RTD/). It is primarily for learning GPGPU hardware architecture and exploring more efficient, flexible approaches to GPU design and iteration.

YAVG uses SpinalHDL plugins and pipelines to organize scheduling, decode, execution, and other functional units as composable modules. Individual units can be rearranged, replaced, or extended to support rapid exploration and implementation of different GPU architectures.

The default design draws on the Vortex GPGPU instruction-set extensions and SIMT microarchitecture, and supports running kernels written in a CUDA-like style.

## ISA and SIMT model

YAVG uses a 32-bit, RISC-V-derived instruction base with Vortex-inspired SIMT control instructions.

The current implementation includes:

- integer arithmetic and logic operations;
- RV32M multiplication, division, and remainder operations;
- branches, jumps, and basic CSR operations;
- byte, halfword, and word loads and stores;
- SIMT control operations including `TMC`, `WSPAWN`, `SPLIT`, `JOIN`, `PRED`, and `BAR`.

## Implementation

The default YAVG implementation is composed from the implementations below. Some modules can be replaced with experimental implementations through the same service interfaces to compare different architectural organizations and optimization approaches.

| Function | Default implementation | Alternative or experimental implementation | Description |
| --- | --- | --- | --- |
| Pipeline organization | `Schedule → Fetch → Decode → Issue → Execute` | Additional or replacement execution plugins | The default core connects pipeline stages through pipeline nodes and services |
| Integer and control execution | Integer ALU, RV32M, control flow, warp control, divergence, barrier, and CSR plugins | Additional `ExecutePlugin` implementations | Each kind of execution logic is connected to the issue stage as an independent plugin |
| Register dependency tracking | `BitmapWarpScoreboardPlugin` | `EntryBasedWarpScoreboardPlugin` | The default implementation tracks pending writeback with a register bitmap; the entry-based implementation uses a fixed number of entries to record destination registers and thread masks |
| Register file | `WarpRegfilePlugin` | — | Each warp has an independent register file with per-thread register values |
| Memory access | `SimpleLoadStorePlugin` | `CoalescedLoadStorePlugin` | The default implementation provides a basic load/store path; the experimental implementation attempts to coalesce memory accesses within a warp |
| SIMT control flow | `WarpDivergencePlugin` | — | `SPLIT`, `JOIN`, `PRED`, and a per-warp reconvergence stack handle branch and loop divergence |

## Quick start

Compile the project:

```bash
sbt compile
```

Generate the default Verilog top:

```bash
sbt "runMain yavg.rtl.YavgTopMain"
```

### RTL simulation

Run simulations with Verilator through SpinalHDL:

```bash
sbt "testOnly yavg.test.CoreCases"
sbt "testOnly yavg.socket.SocketCases"
sbt "testOnly yavg.top.TopCases"
```

Run the full test suite with:

```bash
sbt test
```

### Run kernel tests

Precompiled kernel images and their C sources are stored together under `src/test/c/kernel/` and can be used directly for testing.

```bash
sbt 'testOnly yavg.top.TopCases -- -z "vectorAdd kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "transpose kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "sharedMemoryReduction kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "divergentControlFlow kernel"'
```

### Build kernels

Build the LLVM plugin under `compiler/yavg-pass/` and compile kernels with standard LLVM/Clang:

```bash
# Build the LLVM plugin and all kernels
make build-kernels -j

# Or compile a single kernel (override TOOLCHAIN_PATH / LLVM_DIR if needed)
make build-kernel-vector_add TOOLCHAIN_PATH=/usr/lib/llvm-20/bin
```

### Profiling

Run kernels with lightweight profile-only FST tracing (`YAVG_WAVE=fst YAVG_PROFILE_ONLY=1`) and generate terminal summaries, interactive HTML pipeline heatmaps, and Perfetto traces:

```bash
# Profile a single kernel (or `make profile` for all kernels; set TARGET=top for YavgTop)
make profile-vectorAdd

# Compare two architectural snapshots
uv run --frozen --project tools/profiler yavg-prof diff base.json new.json
```

Outputs are written to `simWorkspace/YavgCore/<kernel>/` (`report.html`, `trace.pftrace`, `summary.json`). See [tools/profiler/README.md](tools/profiler/README.md) for all CLI options and window modes.

## Repository layout

```text
src/
├── main/scala/yavg/
│   ├── rtl/         # SpinalHDL hardware implementation
│   ├── emu/         # Instruction-level reference model
│   ├── isa/         # Instruction definitions and execution models
│   └── test/        # Simulation cases, runners, topology/profile tap, and checkers
├── test/scala/yavg/ # ScalaTest suites
└── test/c/kernel/   # Small C kernel programs
compiler/
└── yavg-pass/       # LLVM plugin for SIMT control flow
tools/
└── profiler/        # Performance profiler (CLI, HTML heatmap, Perfetto export)
fpga/
└── tang_console_138k/ # Experimental board bring-up flow
```

## License

YAVG's original source code is licensed under [Apache-2.0](LICENSE).

## Acknowledgements

YAVG's main architecture and instruction set draw on the Vortex GPGPU project.

YAVG is implemented with SpinalHDL. Its composable plugin, fiber, and pipeline structure draws inspiration from projects such as NaxRiscv and VexiiRiscv.
