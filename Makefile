PASS_SRC   := compiler/yavg-pass
PASS_BUILD := $(PASS_SRC)/build
KERNEL_DIR := src/test/c/kernel

LLVM_DIR ?= $(firstword $(wildcard /usr/lib/llvm-20/lib/cmake/llvm /usr/lib/llvm-*/lib/cmake/llvm))

TARGET ?= core
WINDOW ?= kernel

ifeq ($(TARGET),core)
  SIM_SUITE := yavg.test.CoreCases
  SIM_WS    := simWorkspace/YavgCore
else ifeq ($(TARGET),top)
  SIM_SUITE := yavg.top.TopCases
  SIM_WS    := simWorkspace/YavgTop
else
  $(error Unsupported TARGET='$(TARGET)' (expected: core or top))
endif

KERNELS  := transpose vectorAdd sharedMemoryReduction divergentControlFlow cppFeatures \
            gemm conv2d spmv mandelbrot scan bitonicSort
PROF_CMD := uv run --frozen --project tools/profiler yavg-prof

.DEFAULT_GOAL := help

.PHONY: help gen-platform build-pass build-kernels dis-kernels test sim profile clean

help:
	@echo "Build (LLVM pass & C/C++ kernels):"
	@echo "  make gen-platform                Regenerate C/linker platform configs from Scala params"
	@echo "  make build-pass                  Build LLVM SIMT pass plugin"
	@echo "  make build-kernels               Build all C/C++ kernels (PLATFORM=sim|tang_console)"
	@echo "  make build-kernel-<name>         Build one C/C++ kernel (e.g. vector_add)"
	@echo "  make dis-kernels                 Disassemble all compiled kernels (.dis)"
	@echo ""
	@echo "Simulation & profiling (TARGET=core|top, WINDOW=kernel|active|full):"
	@echo "  make test                        Run full ScalaTest suite (sbt test)"
	@echo "  make sim                         Run all kernel RTL simulations"
	@echo "  make sim-<name>                  Run one kernel simulation (e.g. vectorAdd)"
	@echo "  make profile                     Profile all kernels (profile-only FST + reports)"
	@echo "  make profile-<name>              Profile one kernel (text, json, html, pftrace)"
	@echo ""
	@echo "Maintenance:"
	@echo "  make clean                       Clean LLVM pass and kernel build artifacts"

# --- Build (platform config, LLVM pass & C/C++ kernels) ---

gen-platform:
	sbt "runMain yavg.GenPlatformConfig"

build-pass:
	@if [ ! -f $(PASS_BUILD)/CMakeCache.txt ]; then \
	  cmake -S $(PASS_SRC) -B $(PASS_BUILD) $(if $(LLVM_DIR),-DLLVM_DIR=$(LLVM_DIR),); \
	fi
	+cmake --build $(PASS_BUILD)

build-kernels: build-pass
	$(MAKE) -C $(KERNEL_DIR) all

build-kernel-%: build-pass
	$(MAKE) -C $(KERNEL_DIR) $*

dis-kernels: build-pass
	$(MAKE) -C $(KERNEL_DIR) dis

# --- Simulation & profiling ---

test:
	sbt test

sim:
	sbt 'testOnly $(SIM_SUITE) -- -z "kernel"'

sim-%:
	sbt 'testOnly $(SIM_SUITE) -- -z "$* kernel"'

profile:
	YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly $(SIM_SUITE) -- -z "kernel"'
	@set -e; for k in $(KERNELS); do \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW); \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit json -o $(SIM_WS)/$$k/summary.json; \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit html -o $(SIM_WS)/$$k/report.html; \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit pftrace -o $(SIM_WS)/$$k/trace.pftrace; \
	done

profile-%:
	YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly $(SIM_SUITE) -- -z "$* kernel"'
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW)
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit json -o $(SIM_WS)/$*/summary.json
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit html -o $(SIM_WS)/$*/report.html
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit pftrace -o $(SIM_WS)/$*/trace.pftrace

# --- Maintenance ---

clean:
	$(MAKE) -C $(KERNEL_DIR) clean
	rm -rf $(PASS_BUILD)
