PROJECT := yavg_tang_console
GPRJ := $(PROJECT).gprj
FS := $(CURDIR)/impl/pnr/$(PROJECT).fs
REPO_ROOT := ../..
SBT ?= sbt
PORT ?= /dev/tang_uart
BAUD ?= 115200
UART_TERM ?= picocom
HOST_CMD := uv run --project $(REPO_ROOT)/tools/host yavg-host
KERNEL ?= vector_add
KERNEL_ELF ?= $(REPO_ROOT)/build/tang_console_138k/kernels/$(KERNEL)/$(KERNEL).elf

include tools/gowin/gowin.mk

.PHONY: rtl all-fw uart probe run

rtl:
	cd $(REPO_ROOT) && $(SBT) "runMain yavg.rtl.board.tangconsole.TangConsoleYavgTopMain"

all-fw: rtl build

uart:
	$(UART_TERM) -b $(BAUD) $(PORT)

probe:
	$(HOST_CMD) probe

run:
	$(HOST_CMD) run $(KERNEL_ELF) --uart $(PORT) --baud $(BAUD) --verify
