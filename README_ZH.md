# YAVG — Yet Another Vortex GPGPU

[English](README.md)

YAVG 是一个基于 [SpinalHDL](https://spinalhdl.github.io/SpinalDoc-RTD/) 的实验性 GPGPU 项目，主要用于学习 GPGPU 硬件架构，并探索更高效、灵活的 GPU 设计与迭代方式。

YAVG 通过 SpinalHDL 的 Plugin、Pipeline 等组件将调度、译码、计算等功能单元组织为可组合的模块，使不同功能单元能够被重组、替换或扩展，以支持对不同 GPU 架构设计的快速探索和实现。

当前的默认设计参考了 Vortex GPGPU 的指令集扩展和 SIMT 微架构，并支持运行以类 CUDA 风格编写的 kernel。


## ISA 与 SIMT 模型

YAVG 使用 32 位、RISC-V 派生的指令基础，并加入了受 Vortex 启发的 SIMT 控制指令。

当前实现包含：

- 整数算术和逻辑操作；
- RV32M 乘法、除法和取余操作；
- 分支、跳转和基础 CSR 操作；
- 字节、半字和字粒度的 load/store；
- `TMC`、`WSPAWN`、`SPLIT`、`JOIN`、`PRED` 和 `BAR` 等面向 SIMT 的控制操作。


## 实现

YAVG 的默认实现由下表中的实现组合而成。部分模块可以通过相同的 service
接口替换为实验性实现，用于比较不同的架构组织和优化方案。

| 功能 | 默认实现 | 可替换或实验实现 | 说明 |
| --- | --- | --- | --- |
| 流水线组织 | `Schedule → Fetch → Decode → Issue → Execute` | 可增加或替换执行 plugin | 默认 core 通过 pipeline node 和 service 连接各阶段 |
| 整数与控制执行 | 整数 ALU、RV32M、控制流、warp-control、divergence、barrier、CSR plugin | 可增加新的 `ExecutePlugin` | 每类执行逻辑作为独立 plugin 接入发射阶段 |
| 寄存器依赖跟踪 | `BitmapWarpScoreboardPlugin` | `EntryBasedWarpScoreboardPlugin` | 默认实现用寄存器位图跟踪未完成写回；条目式实现用固定数量的 entry 记录目标寄存器和 thread mask |
| 寄存器文件 | `WarpRegfilePlugin` | — | 每个 warp 使用独立寄存器文件，并按线程保存寄存器值 |
| 内存访问 | `SimpleLoadStorePlugin` | `CoalescedLoadStorePlugin` | 默认实现提供基本 load/store 路径；实验实现尝试合并同一 warp 内的内存访问 |
| SIMT 控制流 | `WarpDivergencePlugin` | — | 使用 `SPLIT`、`JOIN`、`PRED` 和每 warp 的 reconvergence stack 处理分支与循环分歧 |

## 快速开始

编译项目：

```bash
sbt compile
```

生成默认 Verilog 顶层：

```bash
sbt "runMain yavg.rtl.YavgTopMain"
```

### RTL 仿真

通过 SpinalHDL 使用 Verilator 进行仿真：

```bash
sbt "testOnly yavg.test.CoreCases"
sbt "testOnly yavg.socket.SocketCases"
sbt "testOnly yavg.top.TopCases"
```

完整测试套件可通过以下命令运行：

```bash
sbt test
```

### 运行 Kernel 测试

预编译的 kernel 镜像与对应的 C 源码一同存放在 `src/test/c/kernel/` 下，可以直接用于测试。

```bash
sbt 'testOnly yavg.top.TopCases -- -z "vectorAdd kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "transpose kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "sharedMemoryReduction kernel"'
sbt 'testOnly yavg.top.TopCases -- -z "divergentControlFlow kernel"'
```

### 编译 Kernel

使用标准 LLVM/Clang 构建 `compiler/yavg-pass/` 中的插件并编译 kernel：

```bash
# 编译 LLVM 插件与全部 kernel
make build-kernels -j

# 或编译单个 kernel（可按需覆盖 TOOLCHAIN_PATH / LLVM_DIR）
make build-kernel-vector_add TOOLCHAIN_PATH=/usr/lib/llvm-20/bin
```

### 性能分析（Profiling）

使用精简白名单波形（`YAVG_WAVE=fst YAVG_PROFILE_ONLY=1`）运行 kernel 仿真，并自动生成终端报告、交互式 HTML 流水线热力图与 Perfetto 时间线：

```bash
# 分析单个 kernel（`make profile` 跑全部 kernel；加 TARGET=top 切到 YavgTop）
make profile-vectorAdd

# 对比架构改动前后的性能回归
uv run --frozen --project tools/profiler yavg-prof diff base.json new.json
```

报告输出到 `simWorkspace/YavgCore/<kernel>/`（`report.html`、`trace.pftrace`、`summary.json`）。完整参数与窗口说明见 [tools/profiler/README.md](tools/profiler/README.md)。

## 仓库结构

```text
src/
├── main/scala/yavg/
│   ├── rtl/         # SpinalHDL 硬件实现
│   ├── emu/         # 指令级参考模型
│   ├── isa/         # 指令定义与执行模型
│   └── test/        # 仿真用例、runner、拓扑/profile 采集与校验
├── test/scala/yavg/ # ScalaTest 测试套件
└── test/c/kernel/   # 小型 C kernel 程序
compiler/
└── yavg-pass/       # LLVM SIMT 控制流插件
tools/
└── profiler/        # 性能分析工具（CLI、HTML 热力图、Perfetto 导出）
fpga/
└── tang_console_138k/ # 实验性开发板 bring-up 流程
```

## 许可证
YAVG 的原创源码采用 [Apache-2.0](LICENSE) 许可证。

## 致谢
YAVG 的主要架构和指令集参考了 Vortex GPGPU 项目。

YAVG 使用 SpinalHDL 实现，参考了 NaxRiscv 和 VexiiRiscv 等项目的设计思路，以实现高效可扩展的代码架构。
