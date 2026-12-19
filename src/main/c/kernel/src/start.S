#include "yavg_arch.h"

.section .text.init
.global _start
.global yavg_launch_raw

_start:
    /* 1. Initialize global pointer */
    la gp, _got_start

    /* 2. Copy .got from ROM to RAM */
    la a0, _got_start
    la a1, _got_end
    la a2, _got_load
    bgeu a0, a1, _copy_got_done
_copy_got_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_got_loop
_copy_got_done:

    /* 3. Copy .data from ROM to RAM */
    la a0, _data_start
    la a1, _data_end
    la a2, _data_load
    bgeu a0, a1, _copy_data_done
_copy_data_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_data_loop
_copy_data_done:

    /* 4. Copy .shared.data from ROM to SHARED_MEM */
    la a0, _shared_data_start
    la a1, _shared_data_end
    la a2, _shared_data_load
    bgeu a0, a1, _copy_shared_done
_copy_shared_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_shared_loop
_copy_shared_done:

    /* 5. Zero .bss in RAM */
    la a0, _bss_start
    la a1, _bss_end
    bgeu a0, a1, _init_bss_done
_init_bss_loop:
    sw zero, 0(a0)
    addi a0, a0, 4
    bltu a0, a1, _init_bss_loop
_init_bss_done:

    /* 6. Initialize host main() stack and TLS in RAM (isolated from device LOCAL_MEM) */
    la sp, __main_stack_top
    la tp, _main_tls_start

    la a0, _main_tls_start
    la a1, _local_data_end
    la a2, _local_data_start
    sub a1, a1, a2
    add a1, a0, a1
    la a2, _local_data_load
    bgeu a0, a1, _init_main_local_data_done
_init_main_local_data_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _init_main_local_data_loop
_init_main_local_data_done:

    /* Zero host main() NOLOAD .local / .local.bss region */
    la a1, _main_tls_end
    bgeu a0, a1, _init_main_local_bss_done
_init_main_local_bss_loop:
    sw zero, 0(a0)
    addi a0, a0, 4
    bltu a0, a1, _init_main_local_bss_loop
_init_main_local_bss_done:

    /* 7. Run C++ global constructors (.init_array) on thread 0 */
    la s0, __init_array_start
    la s1, __init_array_end
    bgeu s0, s1, _init_array_done
_init_array_loop:
    lw t0, 0(s0)
    jalr ra, t0, 0
    addi s0, s0, 4
    bltu s0, s1, _init_array_loop
_init_array_done:

    /* 8. Invoke main(0, NULL) */
    mv a0, zero
    mv a1, zero
    call main

    /* 9. Halt main thread */
    tmc x0
    j .

.section .text
/*
 * void yavg_launch_raw(unsigned bx, unsigned by, unsigned bz,
 *                      void (*fn)(void*), void* args)
 *
 * Called on warp 0 thread 0: saves host main() context, configures per-socket
 * LOCAL_MEM_STRIDE_LOG2 for the active warp count, spawns all block warps/lanes,
 * runs fn(args), synchronizes at barrier, and returns to main() on warp 0 thread 0.
 */
yavg_launch_raw:
    mul t0, a0, a1
    mul t0, t0, a2
    beqz t0, _launch_empty

    /* Save host callee-saved registers on main() RAM stack */
    addi sp, sp, -64
    sw ra,   0(sp)
    sw s0,   4(sp)
    sw s1,   8(sp)
    sw s2,  12(sp)
    sw s3,  16(sp)
    sw s4,  20(sp)
    sw s5,  24(sp)
    sw s6,  28(sp)
    sw s7,  32(sp)
    sw s8,  36(sp)
    sw s9,  40(sp)
    sw s10, 44(sp)
    sw s11, 48(sp)

    /* Publish launch metadata */
    la t1, blockDim
    sw a0, 0(t1)
    sw a1, 4(t1)
    sw a2, 8(t1)

    la t1, _yavg_launch_fn
    sw a3, 0(t1)

    la t1, _yavg_launch_args
    sw a4, 0(t1)

    la t1, _yavg_launch_total
    sw t0, 0(t1)

    addi t1, t0, THREAD_NUM_PER_WARP - 1
    srl t1, t1, LOG2_THREAD_NUM_PER_WARP
    la t2, _yavg_launch_warps
    sw t1, 0(t2)

    la t2, _yavg_main_sp
    sw sp, 0(t2)

    la t2, _yavg_main_tp
    sw tp, 0(t2)

    /* Compute max per-thread LOCAL_MEM stride K = LOCAL_MEM_SIZE_LOG2 - LOG2_T - ceil_log2(active_warps) */
    li t2, 0
    li t3, 1
_launch_ceil_log2_loop:
    bgeu t3, t1, _launch_ceil_log2_done
    slli t3, t3, 1
    addi t2, t2, 1
    j _launch_ceil_log2_loop
_launch_ceil_log2_done:
    li t3, (LOCAL_MEM_SIZE_LOG2 - LOG2_THREAD_NUM_PER_WARP)
    sub t2, t3, t2

    la t3, _yavg_launch_local_stride_log2
    sw t2, 0(t3)

    /* Configure per-socket LOCAL_MEM_STRIDE_LOG2 MMIO before spawning workers */
    li t3, (SOCKET_CTRL_BASE_ADDR + SOCKET_CTRL_LOCAL_MEM_STRIDE_LOG2_OFFSET)
    sw t2, 0(t3)

    /* Drain launch globals and wait for LOCAL_MEM_STRIDE_LOG2 cfgAck -> BMB rsp */
    fence iorw, iorw

    /* Spawn worker warps (warp 0 falls through into _yavg_worker_entry) */
    la t2, _yavg_worker_entry
    wspawn t1, t2

_yavg_worker_entry:
    la gp, _got_start
    csrr s0, CSR_WARPID
    la t0, _yavg_launch_total
    lw s3, 0(t0)

    /* Compute active thread mask for this warp */
    srl t0, s3, LOG2_THREAD_NUM_PER_WARP
    bltu s0, t0, _launch_aligned_warp
_launch_unaligned_warp:
    li t0, ((1 << LOG2_THREAD_NUM_PER_WARP) - 1)
    and t0, s3, t0
    li t1, 1
    sll t0, t1, t0
    addi t0, t0, -1
    j _launch_set_tmask
_launch_aligned_warp:
    li t0, ((1 << THREAD_NUM_PER_WARP) - 1)
_launch_set_tmask:
    tmc t0

    /* Lanes 1..3 are newly enabled after tmc, so initialize per-lane gp and LOCAL_MEM tp/sp */
    la gp, _got_start
    csrr s2, CSR_THREADID

    la t0, _yavg_launch_local_stride_log2
    lw t1, 0(t0)
    li t2, 1
    sll t2, t2, t1
    sll t1, s2, t1

    la t0, _local_template_start
    add tp, t0, t1
    add sp, tp, t2

    /* Copy .local.data template into each thread's LOCAL_MEM slot */
    la a0, _local_data_start
    la a1, _local_data_end
    la a2, _local_data_load
    add a0, a0, t1
    add a1, a1, t1
    bgeu a0, a1, _launch_local_data_done
_launch_local_data_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _launch_local_data_loop
_launch_local_data_done:

    /* Zero NOLOAD .local / .local.bss in each thread's LOCAL_MEM slot */
    la a0, _local_start
    la a1, _local_end
    add a0, a0, t1
    add a1, a1, t1
    bgeu a0, a1, _launch_local_bss_done
_launch_local_bss_loop:
    sw zero, 0(a0)
    addi a0, a0, 4
    bltu a0, a1, _launch_local_bss_loop
_launch_local_bss_done:

    /* Initialize per-thread threadIdx */
    call yavg_init

    /* Invoke kernel trampoline: fn(args) */
    la t0, _yavg_launch_fn
    lw t1, 0(t0)
    la t0, _yavg_launch_args
    lw a0, 0(t0)
    jalr ra, t1, 0

    /* Synchronize all block warps before exit/return */
    fence iorw, iorw
    la t0, _yavg_launch_warps
    lw t1, 0(t0)
    bar x0, t1

    csrr t0, CSR_WARPID
    bnez t0, _launch_worker_exit

    /* Restore host main() single-thread state, stack, TLS, and registers */
    li t0, 1
    tmc t0
    la t0, _yavg_main_sp
    lw sp, 0(t0)
    la t0, _yavg_main_tp
    lw tp, 0(t0)

    lw ra,   0(sp)
    lw s0,   4(sp)
    lw s1,   8(sp)
    lw s2,  12(sp)
    lw s3,  16(sp)
    lw s4,  20(sp)
    lw s5,  24(sp)
    lw s6,  28(sp)
    lw s7,  32(sp)
    lw s8,  36(sp)
    lw s9,  40(sp)
    lw s10, 44(sp)
    lw s11, 48(sp)
    addi sp, sp, 64
_launch_empty:
    ret

_launch_worker_exit:
    tmc x0
    j .
