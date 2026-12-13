#pragma once

#ifndef THREAD_NUM_PER_WARP
#define THREAD_NUM_PER_WARP 4
#endif
#ifndef WARP_NUM
#define WARP_NUM 8
#endif
#define THREAD_NUM (WARP_NUM * THREAD_NUM_PER_WARP)

#ifndef LOG2_THREAD_NUM_PER_WARP
#define LOG2_THREAD_NUM_PER_WARP 2
#endif
#define CSR_THREADID_IN_WARP 0xCC0
#define CSR_WARPID 0xCC1
#define CSR_TMASK 0xCC4
#define CSR_THREADID 0xF14

#define UART_BASE_ADDR 0xffff0000

#define OPC_CUSTOM0 0x0b
#define F3_BAR 3
#define F7_BAR 0
#define F3_TMC 4
#define F7_TMC 0
#define F3_WSPAWN 4
#define F7_WSPAWN 8

#ifdef __ASSEMBLER__
.macro bar rs1, rs2
    .insn r OPC_CUSTOM0, F3_BAR, F7_BAR, x0, \rs1, \rs2
.endm

.macro wspawn rs1, rs2
    .insn r OPC_CUSTOM0, F3_WSPAWN, F7_WSPAWN, x0, \rs1, \rs2
.endm

.macro tmc rs1
    .insn r OPC_CUSTOM0, F3_TMC, F7_TMC, x0, \rs1, x0
.endm
#endif
