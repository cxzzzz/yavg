PASS_SRC   := compiler/yavg-pass
PASS_BUILD := $(PASS_SRC)/build
KERNEL_DIR := src/test/c/kernel

LLVM_DIR ?= $(firstword $(wildcard /usr/lib/llvm-20/lib/cmake/llvm /usr/lib/llvm-*/lib/cmake/llvm))

PLATFORM ?= yavg_soc
WORK_DIR ?= build/$(PLATFORM)

ifeq ($(PLATFORM),yavg_soc)
  RTL_MAIN := yavg.rtl.soc.YavgSocMain
else ifeq ($(PLATFORM),tang_console_138k)
  RTL_MAIN := yavg.rtl.board.tangconsole.TangConsoleYavgTopMain
endif

TARGET ?= core
WINDOW ?= kernel

ifeq ($(TARGET),core)
  SIM_SUITE := yavg.test.CoreCases
  SIM_WS    := simWorkspace/YavgCore
else ifeq ($(TARGET),soc)
  SIM_SUITE := yavg.soc.SocCases
  SIM_WS    := simWorkspace/YavgSoc
else ifeq ($(TARGET),tang)
  SIM_SUITE := yavg.board.TangConsoleCases
  SIM_WS    := simWorkspace/TangConsoleSimTop
else
  $(error Unsupported TARGET='$(TARGET)' (expected: core, soc, or tang))
endif

KERNEL_DIRS := $(sort $(patsubst $(KERNEL_DIR)/%/,%,$(dir $(wildcard $(KERNEL_DIR)/*/*.cpp $(KERNEL_DIR)/*/*.S))))
KERNELS     := $(shell printf '%s\n' $(KERNEL_DIRS) | sed -E 's/_([a-z0-9])/\U\1/g')
PROF_CMD    := uv run --frozen --project tools/profiler yavg-prof

.DEFAULT_GOAL := help

.PHONY: help rtl ensure-platform build-pass build-kernels dis-kernels test sim profile clean

help:
	@echo "RTL & Firmware Build (PLATFORM=yavg_soc|tang_console_138k, WORK_DIR=build/\$$PLATFORM):"
	@echo "  make rtl                         Dump Verilog + C/linker platform files to \$$WORK_DIR/{rtl,platform}"
	@echo "  make build-pass                  Build LLVM SIMT pass plugin"
	@echo "  make build-kernels               Build all C/C++ kernels into \$$WORK_DIR/kernels"
	@echo "  make build-kernel-<name>         Build one C/C++ kernel (e.g. vector_add)"
	@echo "  make dis-kernels                 Disassemble all compiled kernels (.dis)"
	@echo ""
	@echo "Simulation & profiling (TARGET=core|soc|tang, WINDOW=kernel|active|full):"
	@echo "  make test                        Run full ScalaTest suite (kernels auto-built per workspace)"
	@echo "  make sim                         Run all kernel RTL simulations"
	@echo "  make sim-<name>                  Run one kernel simulation (e.g. vectorAdd)"
	@echo "  make profile                     Profile all kernels (profile-only FST + reports)"
	@echo "  make profile-<name>              Profile one kernel (text, json, html, pftrace)"
	@echo ""
	@echo "Maintenance:"
	@echo "  make clean                       Clean build/ and LLVM pass artifacts"

# --- RTL, platform config, LLVM pass & C/C++ kernels ---

rtl:
ifndef RTL_MAIN
	$(error Unsupported PLATFORM='$(PLATFORM)' for `make rtl` (expected: yavg_soc or tang_console_138k))
endif
	sbt "runMain $(RTL_MAIN) $(WORK_DIR)"

ensure-platform:
	@if [ ! -f "$(WORK_DIR)/platform/yavg_platform.h" ] || [ ! -f "$(WORK_DIR)/platform/platform_mem.ld" ]; then \
	  $(MAKE) rtl PLATFORM=$(PLATFORM) WORK_DIR=$(WORK_DIR); \
	fi

build-pass:
	@if [ ! -f $(PASS_BUILD)/CMakeCache.txt ]; then \
	  cmake -S $(PASS_SRC) -B $(PASS_BUILD) $(if $(LLVM_DIR),-DLLVM_DIR=$(LLVM_DIR),); \
	fi
	+cmake --build $(PASS_BUILD)

build-kernels: build-pass ensure-platform
	+$(MAKE) -C $(KERNEL_DIR) WORK_DIR=$(abspath $(WORK_DIR)) all

build-kernel-%: build-pass ensure-platform
	+$(MAKE) -C $(KERNEL_DIR) WORK_DIR=$(abspath $(WORK_DIR)) $*

dis-kernels: build-pass ensure-platform
	+$(MAKE) -C $(KERNEL_DIR) WORK_DIR=$(abspath $(WORK_DIR)) dis

# --- Simulation & profiling ---

test:
	sbt test

sim:
	sbt 'testOnly $(SIM_SUITE) -- -n kernel'

sim-%:
	sbt 'testOnly $(SIM_SUITE) -- -n $*Kernel'

profile:
	YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly $(SIM_SUITE) -- -n kernel'
	@set -e; for k in $(KERNELS); do \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW); \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit json -o $(SIM_WS)/$$k/summary.json; \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit html -o $(SIM_WS)/$$k/report.html; \
	  $(PROF_CMD) analyze $(SIM_WS)/$$k --window $(WINDOW) --emit pftrace -o $(SIM_WS)/$$k/trace.pftrace; \
	done

profile-%:
	YAVG_WAVE=fst YAVG_PROFILE_ONLY=1 sbt 'testOnly $(SIM_SUITE) -- -n $*Kernel'
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW)
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit json -o $(SIM_WS)/$*/summary.json
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit html -o $(SIM_WS)/$*/report.html
	$(PROF_CMD) analyze $(SIM_WS)/$* --window $(WINDOW) --emit pftrace -o $(SIM_WS)/$*/trace.pftrace

# --- Maintenance ---

clean:
	rm -rf build $(PASS_BUILD)
