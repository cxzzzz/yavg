PROJECT ?= $(notdir $(CURDIR))
GPRJ ?= $(PROJECT).gprj
GOWIN_TOOLS_DIR := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))
TARGET_DIR := $(abspath $(GOWIN_TOOLS_DIR)/../..)
BUILD_TCL ?= $(GOWIN_TOOLS_DIR)/build-project.tcl

GOWIN_SH ?= gw_sh
GOWIN_GLOBAL_FREQ ?= default
PROGRAMMER_CLI ?= programmer_cli

DEVICE ?= GW5AST-138B
FREQ ?= 2.5MHz
FS ?= $(CURDIR)/impl/pnr/$(PROJECT).fs
CABLE_INDEX ?= 4
LOCATION ?=

export LOCATION

.PHONY: all build program-sram scan scan-cables clean

all: build

build:
	$(GOWIN_SH) $(BUILD_TCL) $(GPRJ) $(GOWIN_GLOBAL_FREQ)

program-sram:
	$(TARGET_DIR)/tools/program/program-sram.sh $(FS) $(DEVICE) $(FREQ) $(CABLE_INDEX)

scan scan-cables:
	$(PROGRAMMER_CLI) --scan-cables

clean:
	rm -rf impl
