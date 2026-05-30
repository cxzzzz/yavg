# Tang Console 138K Bring-Up

This is the first minimal FPGA bring-up path for `TangConsoleYavgTop`.

The board flow is intentionally simple: generate Spinal RTL, build the static
Gowin project, program FPGA SRAM, then use the UART loader to load a kernel.

## Board Assumptions

- Board: Tang 138K Console 32001C
- FPGA device: `GW5AST-138B`, `GW5AST-LV138PG484AC1/I0`
- Clock: `clk` on `V22`, 50 MHz input; `src/top.sv` uses Gowin PLL IP to drive YAVG at 6 MHz
- Reset: `resetn` on `AA13`, USER_BUTTON0 / EX_KEY.0, active low
- UART: `txp` on `U15`, `rxp` on `V14`, 115200 8N1
- LEDs: `done_led` on `G11`, `ready_led` on `U12`, `sys_act` on `V13`

## Generate RTL

```bash
sbt "runMain yavg.rtl.board.tangconsole.TangConsoleYavgTopMain"
```

Generated Verilog is written to `build/tang_console_138k/rtl`.

From this directory, the same step is available as:

```bash
make rtl
```

## Build FPGA Bitstream

Build with Gowin command-line mode:

```bash
make build
```

or generate RTL and build the Gowin project in one command:

```bash
make all-fw
```

The Makefile runs:

```bash
gw_sh tools/gowin/build-project.tcl yavg_tang_console.gprj
```

For the initial downclocked build, constrain Gowin synthesis to the YAVG clock:

```bash
make build GOWIN_GLOBAL_FREQ=6
```

The generated SRAM bitstream is expected at:

```text
fpga/tang_console_138k/impl/pnr/yavg_tang_console.fs
```

If `gw_sh` is not on `PATH`, override it:

```bash
make build GOWIN_SH=/path/to/gw_sh
```

## Program FPGA SRAM

List connected Gowin download cables:

```bash
make scan
```

Program the generated `.fs` into volatile FPGA SRAM:

```bash
make program-sram
```

The default programming command uses:

```text
device      GW5AST-138B
run mode    2 (SRAM Program)
frequency   2.5MHz
cable index 4 (USB Debugger A)
```

Override the cable location if needed:

```bash
make program-sram LOCATION=4162
```

## Build A Kernel Image

Use the static small-memory linker for this target:

```bash
TOOLCHAIN_PATH=/path/to/llvm/bin \
LD_SCRIPT=$PWD/src/main/c/kernel/linker_tang_console.ld \
scons
```

Memory map:

```text
ROM        0x00000000  32 KiB
SHARED_MEM 0x80000000  16 KiB
LOCAL_MEM  0x88000000  64 KiB
RAM        0x90000000  64 KiB
UART       0xffff0000  32 B
```

## UART Loader

The FPGA top uses one physical UART. While the loader is active, `txp` is driven by
the loader. After `START`, `txp` switches to the SoC UART for kernel `printf`.

Protocol is binary little-endian, `115200 8N1`:

```text
SYNC    55 55 55 55 55 55 55 55       -> 79 55 55 55 55 55
WRITE32 59 01 addr[4] data[4]          -> 79 status 00 00 00 00
READ32  59 02 addr[4]                  -> 79 status data[4]
START   59 03 startup_pc[4] arg[4]     -> 79 status 00 00 00 00
ERROR                                      79 ee code 00 00 00
```

Only aligned 32-bit accesses are supported in this first version.

Example host command:

```bash
python3 tools/loader/yavg_uart_loader.py --port /dev/ttyUSB0 path/to/kernel.bin --start 0x0
```

## Constraints

Use `constraints/tang_console_138k.cst` as the minimal pin constraint file. It only
constrains clock, reset, UART, and the three status LEDs. `constraints/timing.sdc`
declares the 50 MHz input clock and the PLL-generated YAVG clock.
