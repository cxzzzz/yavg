#include "yavg_arch.h"

.section .text.init
.global _start
.global yavg_launch_raw

_start:
    /* 1. 初始化全局指针寄存器 GP */
    la gp, _got_start

    /* 2. 从 ROM 拷贝 .got 段到 RAM */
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

    /* 3. 从 ROM 拷贝 .data 段到 RAM */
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

    /* 4. 从 ROM 拷贝 .shared.data 段到共享内存 */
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

    /* 5. 清零 .bss 段 */
    la a0, _bss_start
    la a1, _bss_end
    bgeu a0, a1, _init_bss_done
_init_bss_loop:
    sw zero, 0(a0)
    addi a0, a0, 4
    bltu a0, a1, _init_bss_loop
_init_bss_done:

    /* 6. 初始化 thread 0 栈指针与本地内存指针 */
    la sp, __stack_pool_end
    la tp, _local_template_start

    la a0, _local_data_start
    la a1, _local_data_end
    la a2, _local_data_load
    bgeu a0, a1, _init_t0_local_done
_init_t0_local_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _init_t0_local_loop
_init_t0_local_done:

    /* 7. 单线程执行 C++ 全局构造函数表 (.init_array) */
    la s0, __init_array_start
    la s1, __init_array_end
    bgeu s0, s1, _init_array_done
_init_array_loop:
    lw t0, 0(s0)
    jalr ra, t0, 0
    addi s0, s0, 4
    bltu s0, s1, _init_array_loop
_init_array_done:

    /* 8. 跳转到主程序 main(0, NULL) */
    mv a0, zero
    mv a1, zero
    call main

    /* 9. 退出主线程 */
    tmc x0
    j .

.section .text
/*
 * void yavg_launch_raw(unsigned bx, unsigned by, unsigned bz,
 *                      void (*fn)(void*), void* args)
 *
 * 由 warp 0 thread 0 调用：保存主线程上下文、拉起 block 内全部 warp/thread、
 * 执行 fn(args)、barrier 汇聚后非 0 warp 退出，warp 0 切回单线程并返回 main。
 */
yavg_launch_raw:
    mul t0, a0, a1
    mul t0, t0, a2
    beqz t0, _launch_empty

    /* 保存主线程 callee-saved 寄存器到当前栈帧 */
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

    /* 写入全局 launch 上下文 */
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

    /* 确保 launch 上下文对新拉起的 warp 可见 */
    fence iorw, iorw

    /* 拉起 worker warps（warp 0 落入 _yavg_worker_entry） */
    la t2, _yavg_worker_entry
    wspawn t1, t2

_yavg_worker_entry:
    la gp, _got_start
    csrr s0, CSR_WARPID
    la t0, _yavg_launch_total
    lw s3, 0(t0)

    /* 计算当前 warp 应激活的线程掩码 */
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

    /* 激活 lane 1..3 后，每条 lane 各自初始化 gp / sp / tp */
    la gp, _got_start
    csrr s2, CSR_THREADID

    /*
     * 无分支计算每条 lane 的 sp（避免 warp 0 内 lane 0 与 lane 1..3 发散）：
     *   tid == 0 -> _yavg_main_sp（保留 main 栈帧和参数包）
     *   tid != 0 -> __stack_pool_end - (tid << __per_thread_stack_size_log2)
     */
    la t1, __per_thread_stack_size_log2
    sll t0, s2, t1
    la t1, __stack_pool_end
    sub t0, t1, t0

    la t2, _yavg_main_sp
    lw t1, 0(t2)

    sltiu t2, s2, 1
    sub t2, zero, t2
    xor t1, t1, t0
    and t1, t1, t2
    xor sp, t0, t1

    /* 初始化 tp 并拷贝 .local.data 模板 */
    la t0, _local_template_start
    la t1, __per_thread_local_size_log2
    sll t1, s2, t1
    add tp, t0, t1

    la a0, _local_data_start
    la a1, _local_data_end
    la a2, _local_data_load
    add a0, a0, t1
    add a1, a1, t1
    bgeu a0, a1, _launch_local_done
_launch_local_loop:
    lw t0, 0(a2)
    sw t0, 0(a0)
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _launch_local_loop
_launch_local_done:

    /* 计算每条线程的 threadIdx */
    call yavg_init

    /* 调用 kernel trampoline: fn(args) */
    la t0, _yavg_launch_fn
    lw t1, 0(t0)
    la t0, _yavg_launch_args
    lw a0, 0(t0)
    jalr ra, t1, 0

    /* 全 block 同步后再退出/返回 */
    fence iorw, iorw
    la t0, _yavg_launch_warps
    lw t1, 0(t0)
    bar x0, t1

    csrr t0, CSR_WARPID
    bnez t0, _launch_worker_exit

    /* Warp 0 切回单线程，恢复主线程栈和寄存器并返回 main */
    li t0, 1
    tmc t0
    la t0, _yavg_main_sp
    lw sp, 0(t0)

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
