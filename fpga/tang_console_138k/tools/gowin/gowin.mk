PROJECT ?= $(notdir $(CURDIR))
GPRJ ?= $(PROJECT).gprj
GOWIN_TOOLS_DIR := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))
TARGET_DIR := $(abspath $(GOWIN_TOOLS_DIR)/../..)
BUILD_TCL ?= $(GOWIN_TOOLS_DIR)/build-project.tcl

GOWIN_SH ?= gw_sh
PROGRAMMER_CLI ?= programmer_cli

DEVICE ?= GW5AST-138B
FREQ ?= 2.5MHz
FS ?= $(CURDIR)/impl/pnr/$(PROJECT).fs
CABLE_INDEX ?= 4
LOCATION ?=

export LOCATION
export PROGRAMMER_CLI

.PHONY: all build synth program-sram scan scan-cables clean

all: build

build:
	$(GOWIN_SH) $(BUILD_TCL) $(GPRJ) all

synth:
	$(GOWIN_SH) $(BUILD_TCL) $(GPRJ) syn

program-sram:
	@if [ -x "$(TARGET_DIR)/tools/program/ftdi-mode.sh" ]; then \
		"$(TARGET_DIR)/tools/program/ftdi-mode.sh" status; \
	fi
	$(TARGET_DIR)/tools/program/program-sram.sh $(FS) $(DEVICE) $(FREQ) $(CABLE_INDEX)

scan scan-cables:
	$(PROGRAMMER_CLI) --scan-cables

clean:
	rm -rf impl
