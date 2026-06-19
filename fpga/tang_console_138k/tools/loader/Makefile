PYTHON ?= python3
PORT ?= /dev/ttyUSB0
BAUD ?= 115200
BASE ?= 0x00000000
START ?= 0x00000000
ARG ?= 0x00000000
WORDS ?= 16
REPEATS ?= 4
SUDO ?= sudo

LOADER := $(CURDIR)/yavg_uart_loader.py
FTDI_MODE := $(abspath $(CURDIR)/../program/ftdi-mode.sh)

ifdef BIN
IMAGE := $(BIN)
endif

.PHONY: help load load-verify load-verify-after repair dump terminal terminal-verify uart-mode program-mode mode-status ports

help:
	@printf '%s\n' 'Usage:'
	@printf '%s\n' '  make load BIN=path/to/image.bin PORT=/dev/ttyUSB0'
	@printf '%s\n' '  make load-verify BIN=path/to/image.bin PORT=/dev/ttyUSB0'
	@printf '%s\n' '  make load-verify-after BIN=path/to/image.bin PORT=/dev/ttyUSB0'
	@printf '%s\n' '  make repair BIN=path/to/image.bin PORT=/dev/ttyUSB0'
	@printf '%s\n' '  make dump BIN=path/to/image.bin PORT=/dev/ttyUSB0 WORDS=16'
	@printf '%s\n' '  make dump-skip-load BIN=path/to/image.bin PORT=/dev/ttyUSB0 WORDS=16 REPEATS=4'
	@printf '%s\n' '  make terminal BIN=path/to/image.bin PORT=/dev/ttyUSB0'
	@printf '%s\n' '  make uart-mode'
	@printf '%s\n' '  make ports'
	@printf '%s\n' ''
	@printf '%s\n' 'Mode helpers:'
	@printf '%s\n' '  uart-mode     switch FTDI USB interface to /dev/ttyUSB* mode (uses sudo)'
	@printf '%s\n' '  program-mode  switch FTDI USB interface back to programmer_cli mode (uses sudo)'
	@printf '%s\n' '  mode-status   show FTDI rule/module/tty state'
	@printf '%s\n' '  ports         list serial ports detected by pyserial'
	@printf '%s\n' ''
	@printf '%s\n' 'Variables:'
	@printf '%s\n' '  BIN      flat binary image to load (required)'
	@printf '%s\n' '  PORT     serial port (default: /dev/ttyUSB0)'
	@printf '%s\n' '  BAUD     serial baud rate (default: 115200)'
	@printf '%s\n' '  BASE     load base address (default: 0x00000000)'
	@printf '%s\n' '  START    startup PC (default: 0x00000000)'
	@printf '%s\n' '  ARG      startup argument (default: 0x00000000)'
	@printf '%s\n' '  SUDO     sudo command for mode switching (default: sudo)'

uart-mode:
	$(SUDO) $(FTDI_MODE) uart

program-mode:
	$(SUDO) $(FTDI_MODE) program

mode-status:
	$(FTDI_MODE) status

ports:
	$(PYTHON) -m serial.tools.list_ports -v

load:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG)

load-verify:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --verify

load-verify-after:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --verify-after-load

repair:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --repair-passes 4 --verify-after-load --terminal

dump:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --dump-words $(WORDS)

dump-skip-load:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --skip-load --dump-words $(WORDS) --dump-repeats $(REPEATS) --no-start

terminal:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --terminal

terminal-verify:
	@test -n "$(IMAGE)" || { printf '%s\n' 'error: BIN=path/to/image.bin is required' >&2; exit 2; }
	$(PYTHON) $(LOADER) "$(IMAGE)" --port "$(PORT)" --baud $(BAUD) --base $(BASE) --start $(START) --arg $(ARG) --verify --terminal
