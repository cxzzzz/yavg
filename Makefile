PASS_SRC   := compiler/yavg-pass
PASS_BUILD := $(PASS_SRC)/build
KERNEL_DIR := src/test/c/kernel

LLVM_DIR ?= $(firstword $(wildcard /usr/lib/llvm-20/lib/cmake/llvm /usr/lib/llvm-*/lib/cmake/llvm))

.PHONY: pass kernels dis test clean

pass:
	@if [ ! -f $(PASS_BUILD)/CMakeCache.txt ]; then \
	  cmake -S $(PASS_SRC) -B $(PASS_BUILD) $(if $(LLVM_DIR),-DLLVM_DIR=$(LLVM_DIR),); \
	fi
	+cmake --build $(PASS_BUILD)

kernels: pass
	$(MAKE) -C $(KERNEL_DIR) all

kernel-%: pass
	$(MAKE) -C $(KERNEL_DIR) $*

dis: pass
	$(MAKE) -C $(KERNEL_DIR) dis

test:
	sbt test

clean:
	$(MAKE) -C $(KERNEL_DIR) clean
	rm -rf $(PASS_BUILD)
