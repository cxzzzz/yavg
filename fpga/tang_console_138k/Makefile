PROJECT := yavg_tang_console
GPRJ := $(PROJECT).gprj
FS := $(CURDIR)/impl/pnr/$(PROJECT).fs
REPO_ROOT := ../..
SBT ?= sbt
PORT ?= /dev/tang_uart
BAUD ?= 115200
UART_TERM ?= picocom

include tools/gowin/gowin.mk

.PHONY: rtl all-fw uart

rtl:
	cd $(REPO_ROOT) && $(SBT) "runMain yavg.rtl.board.tangconsole.TangConsoleYavgTopMain"

all-fw: rtl build

uart:
	$(UART_TERM) -b $(BAUD) $(PORT)
