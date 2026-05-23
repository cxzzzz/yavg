#include "yavg_arch.h"

.section .text.init
.global _start
.global blockDim

//.equ THREAD_NUM, 4
//.equ WARP_NUM, (THREAD_NUM + THREAD_NUM_PER_WARP - 1)  / THREAD_NUM_PER_WARP

_start:

    /* 5. 初始化全局指针寄存器 GP (gp) */
    la gp, _got_start   # 指向GOT表的开始，用于快速访问全局变量

    /* 2. 从 ROM 拷贝 .got 段到 RAM */
    la a0, _got_start   # RAM 目标地址
    la a1, _got_end
    la a2, _got_load    # ROM 中的加载地址
    bgeu a0, a1, _copy_got_2    # 如果目标地址 >= 结束地址，跳过拷贝
_copy_got_1:
    lw t0, 0(a2)        # 从 ROM 读取 32 位数据
    sw t0, 0(a0)        # 写入 RAM
    addi a0, a0, 4      # 移动到下一个字
    addi a2, a2, 4
    bltu a0, a1, _copy_got_1     # 循环直到拷贝完成
_copy_got_2:

    /* 3. 从 ROM 拷贝 .data 段到 RAM（若需加载初始化数据） */
    la a0, _data_start  # RAM 目标地址
    la a1, _data_end
    la a2, _data_load   # ROM 中的加载地址（由链接脚本 AT> 指定）
    bgeu a0, a1, _copy_data_2
_copy_data_1:
    lw t0, 0(a2)        # 从 ROM 读取 32 位数据
    sw t0, 0(a0)        # 写入 RAM
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_data_1
_copy_data_2:

    /* 3.1 从 ROM 拷贝 .shared.data 段到共享内存 */
    la a0, _shared_data_start  # 共享内存目标地址
    la a1, _shared_data_end
    la a2, _shared_data_load   # ROM 中的加载地址
    bgeu a0, a1, _copy_shared_2
_copy_shared_1:
    lw t0, 0(a2)        # 从 ROM 读取 32 位数据
    sw t0, 0(a0)        # 写入共享内存
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_shared_1
_copy_shared_2:

    /* 4. 清零 .bss 段 */
    la a0, _bss_start
    la a1, _bss_end
    bgeu a0, a1, _init_bss_2
_init_bss_1:
    sw zero, 0(a0)      # RV32 使用 sw 而非 sd
    addi a0, a0, 4
    bltu a0, a1, _init_bss_1
_init_bss_2:

    call calc_blockdim_total

    addi s2, s3, THREAD_NUM_PER_WARP - 1
    srl s2, s2, LOG2_THREAD_NUM_PER_WARP  // div_ceil(blockDim , THREAD_NUM_PER_WARP)

    //初始化thread的sp
    //初始化warp
    la t0, _warp_start
    wspawn s2, t0

_warp_start:
    csrr s0, CSR_WARPID

    // 启动新的warp以后，重新加载blockDim(第一次加载只加载到了warp 0)
    call calc_blockdim_total

    addi s2, s3, THREAD_NUM_PER_WARP - 1
    srl s2, s2, LOG2_THREAD_NUM_PER_WARP  // div_ceil(blockDim , THREAD_NUM_PER_WARP)

    //初始化thread
    srl t0, s3, LOG2_THREAD_NUM_PER_WARP // div_floor(blockDim , THREAD_NUM_PER_WARP)
    bltu s0, t0, _init_thread_2
_init_thread_1: // unaligned warp
    li t0, ((1 << LOG2_THREAD_NUM_PER_WARP) - 1) //  thread_num_mask
    and t0, s3, t0  // thread_num_in_warp = thread_num & thread_num_mask
    li t1, 1
    sll t0, t1, t0 
    addi t0, t0, -1 // thread_mask_in_warp = (1 << thread_num_in_warp) - 1
    j _init_thread_end
_init_thread_2: // aligned warp
    li t0, ((1 << THREAD_NUM_PER_WARP) - 1)
_init_thread_end:
    tmc t0

    /* 1. 初始化栈指针（RV32 使用 32 位地址） */
    csrr s1, CSR_THREADID_IN_WARP 
    csrr s2, CSR_THREADID
    // 启动新thread以后，重新加载blockDim(前几次只加载到每个warp的第一个thread)
    call calc_blockdim_total
    addi t0, s3, -1
    sub t0, t0, s2
    la t1, __per_thread_stack_size_log2
    sll t0, t0, t1
    la sp, __stack_pool_end
    sub sp, sp, t0


    /* 3.2 初始化 tp，并从 ROM 拷贝 .local.data 模板到当前线程本地内存 */
    //初始化tp
    la a0, _local_template_start
    la t1, __per_thread_local_size_log2
    sll t0, s2, t1
    add tp, a0, t0

    la a0, _local_data_start
    la a1, _local_data_end
    la a2, _local_data_load
    add a0, a0, t0
    add a1, a1, t0

    bgeu a0, a1, _copy_local_2
_copy_local_1:
    lw t0, 0(a2)        # 从 ROM 读取 32 位数据
    sw t0, 0(a0)        # 写入本地内存
    addi a0, a0, 4
    addi a2, a2, 4
    bltu a0, a1, _copy_local_1
_copy_local_2:


    /* 6. 初始化参数寄存器（如果需要） */
    mv a0, zero         # 通常main函数参数argc=0
    mv a1, zero         # argv=NULL

    call yavg_init

    /* 7. 跳转到 C 主程序 */
    call main

    /* 8. 退出线程 */
    .insn r 0xb, 0x4, 0x0, x0, x0, x0

    /* 9. 主程序返回后死循环 */
    j .

calc_blockdim_total:
    la t0, blockDim  // 
    lw s3, 0(t0) // blockDim.x
    lw s4, 4(t0) // blockDim.y
    lw s5, 8(t0) // blockDim.z
    mul s3, s3, s4 // blockDim.x * blockDim.y
    mul s3, s3, s5 // blockDim.x * blockDim.y * blockDim.z
    ret
