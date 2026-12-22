ROOT_DIR     := $(abspath ../../../..)
RUNTIME_DIR  := $(ROOT_DIR)/src/main/c/kernel
RUNTIME_INC  := $(RUNTIME_DIR)/include
RUNTIME_SRC  := $(RUNTIME_DIR)/src

WORK_DIR     ?= $(ROOT_DIR)/build/yavg_soc
ABS_WORK_DIR := $(abspath $(WORK_DIR))
PLATFORM_DIR := $(ABS_WORK_DIR)/platform
BUILD_DIR    := $(ABS_WORK_DIR)/kernels

TOOLCHAIN_PATH ?= $(if $(wildcard /usr/lib/llvm-20/bin/clang++),/usr/lib/llvm-20/bin,)
TOOL_PREFIX    := $(if $(TOOLCHAIN_PATH),$(TOOLCHAIN_PATH)/,)

CLANG        := $(TOOL_PREFIX)clang
CLANGXX      := $(TOOL_PREFIX)clang++
OPT          := $(TOOL_PREFIX)opt
LLC          := $(TOOL_PREFIX)llc
LLD          := $(TOOL_PREFIX)ld.lld
LLVM_OBJCOPY := $(TOOL_PREFIX)llvm-objcopy
LLVM_OBJDUMP := $(TOOL_PREFIX)llvm-objdump

PASS_PLUGIN   ?= $(ROOT_DIR)/compiler/yavg-pass/build/LLVMYAVG.so
LLC_OPT_LEVEL ?= 2
LD_SCRIPT     ?= $(RUNTIME_DIR)/linker.ld
PLATFORM_LD   := $(PLATFORM_DIR)/platform_mem.ld
PLATFORM_HDR  := $(PLATFORM_DIR)/yavg_platform.h

TRIPLE        := riscv32-none-elf
MARCH         := rv32ima
MABI          := ilp32
EMULATION     := elf32lriscv
PASS_PIPELINE := always-inline,function(mem2reg,mergereturn,loop-simplify,structurizecfg,yavg-lower-simt-cf)

CXX_FLAGS := -target $(TRIPLE) -march=$(MARCH) -mabi=$(MABI) -O0 -Xclang -disable-O0-optnone \
             -std=c++17 -fno-exceptions -fno-rtti -fno-threadsafe-statics -fno-use-cxa-atexit \
             -nostdlib -ffreestanding -fno-discard-value-names -I$(RUNTIME_INC) -I$(PLATFORM_DIR)
LLC_FLAGS := -mtriple=$(TRIPLE) -march=riscv32 -O$(LLC_OPT_LEVEL)
ASM_FLAGS := -target $(TRIPLE) -march=$(MARCH) -mabi=$(MABI) -I$(RUNTIME_INC) -I$(PLATFORM_DIR)
LD_FLAGS  := -L$(PLATFORM_DIR) -T $(LD_SCRIPT) -m $(EMULATION) -nostdlib -static
OBJCOPY_SECTIONS := --only-section=.text --only-section=.rodata --only-section=.init_array \
                    --only-section=.got --only-section=.local.data \
                    --only-section=.data --only-section=.shared.data

RUNTIME_CXX_SRCS := $(sort $(wildcard $(RUNTIME_SRC)/*.cpp))
RUNTIME_ASM_SRCS := $(sort $(wildcard $(RUNTIME_SRC)/*.S))
RUNTIME_OBJS     := $(patsubst $(RUNTIME_SRC)/%.cpp,$(BUILD_DIR)/runtime/%.o,$(RUNTIME_CXX_SRCS)) \
                    $(patsubst $(RUNTIME_SRC)/%.S,$(BUILD_DIR)/runtime/%.o,$(RUNTIME_ASM_SRCS))
RUNTIME_DEPS     := $(patsubst $(RUNTIME_SRC)/%.cpp,$(BUILD_DIR)/runtime/%.d,$(RUNTIME_CXX_SRCS)) \
                    $(patsubst $(RUNTIME_SRC)/%.S,$(BUILD_DIR)/runtime/%.d,$(RUNTIME_ASM_SRCS))

KERNELS := $(sort $(patsubst %/,%,$(dir $(wildcard */*.cpp */*.S))))
ALL_DEPS := $(RUNTIME_DEPS)

.SECONDARY:
.PHONY: all dis clean $(KERNELS) $(addsuffix .dis,$(KERNELS))

all: $(KERNELS)

dis: $(addsuffix .dis,$(KERNELS))

$(PLATFORM_HDR) $(PLATFORM_LD):
	$(error Missing platform files in $(PLATFORM_DIR); dump RTL/platform first (e.g. `make rtl`))

# Shared runtime compilation rules
$(BUILD_DIR)/runtime/%.raw.ll: $(RUNTIME_SRC)/%.cpp $(PLATFORM_HDR)
	@mkdir -p $(dir $@)
	$(CLANGXX) $(CXX_FLAGS) -MMD -MP -MF $(@:.raw.ll=.d) -MT $@ -S -emit-llvm $< -o $@

$(BUILD_DIR)/runtime/%.o: $(RUNTIME_SRC)/%.S $(PLATFORM_HDR)
	@mkdir -p $(dir $@)
	$(CLANG) $(ASM_FLAGS) -MMD -MP -MF $(@:.o=.d) -MT $@ -c $< -o $@

# Common IR -> SIMT pass -> asm -> obj -> bin/dis rules
%.ll: %.raw.ll $(PASS_PLUGIN)
	$(OPT) -S $< -o $@ -load-pass-plugin=$(PASS_PLUGIN) -passes='$(PASS_PIPELINE)'

%.s: %.ll
	$(LLC) $(LLC_FLAGS) $< -o $@

%.o: %.s
	$(CLANG) $(ASM_FLAGS) -c $< -o $@

%.bin: %.elf
	$(LLVM_OBJCOPY) -O binary $< $@ $(OBJCOPY_SECTIONS)

%.dis: %.elf
	$(LLVM_OBJDUMP) -d $< > $@

# Per-kernel target template
define KERNEL_TEMPLATE
$(1)_CXX_SRCS := $$(sort $$(wildcard $(1)/*.cpp))
$(1)_ASM_SRCS := $$(sort $$(wildcard $(1)/*.S))
$(1)_OBJS     := $$(patsubst $(1)/%.cpp,$(BUILD_DIR)/$(1)/%.o,$$($(1)_CXX_SRCS)) \
                 $$(patsubst $(1)/%.S,$(BUILD_DIR)/$(1)/%.o,$$($(1)_ASM_SRCS))
$(1)_DEPS     := $$(patsubst $(1)/%.cpp,$(BUILD_DIR)/$(1)/%.d,$$($(1)_CXX_SRCS)) \
                 $$(patsubst $(1)/%.S,$(BUILD_DIR)/$(1)/%.d,$$($(1)_ASM_SRCS))
ALL_DEPS      += $$($(1)_DEPS)

$(BUILD_DIR)/$(1)/%.raw.ll: $(1)/%.cpp $$(PLATFORM_HDR)
	@mkdir -p $$(dir $$@)
	$$(CLANGXX) $$(CXX_FLAGS) -MMD -MP -MF $$(@:.raw.ll=.d) -MT $$@ -S -emit-llvm $$< -o $$@

$(BUILD_DIR)/$(1)/%.o: $(1)/%.S $$(PLATFORM_HDR)
	@mkdir -p $$(dir $$@)
	$$(CLANG) $$(ASM_FLAGS) -MMD -MP -MF $$(@:.o=.d) -MT $$@ -c $$< -o $$@

$(BUILD_DIR)/$(1)/$(1).elf: $$($(1)_OBJS) $$(RUNTIME_OBJS) $$(LD_SCRIPT) $$(PLATFORM_LD)
	@mkdir -p $$(dir $$@)
	$$(LLD) $$(LD_FLAGS) $$($(1)_OBJS) $$(RUNTIME_OBJS) -o $$@

$(1): $(BUILD_DIR)/$(1)/$(1).bin

$(1).dis: $(BUILD_DIR)/$(1)/$(1).dis
endef

$(foreach k,$(KERNELS),$(eval $(call KERNEL_TEMPLATE,$(k))))

clean:
	rm -rf $(BUILD_DIR)

-include $(ALL_DEPS)
