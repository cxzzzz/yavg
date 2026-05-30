PROJECT := yavg_tang_console
GPRJ := $(PROJECT).gprj
FS := $(CURDIR)/impl/pnr/$(PROJECT).fs
REPO_ROOT := ../..
SBT ?= sbt

include tools/gowin/gowin.mk

.PHONY: rtl all-fw

rtl:
	cd $(REPO_ROOT) && $(SBT) "runMain yavg.rtl.board.tangconsole.TangConsoleYavgTopMain"

all-fw: rtl build
