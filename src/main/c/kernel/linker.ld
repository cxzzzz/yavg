/* 内存布局（需根据硬件手册调整） */
MEMORY {
    ROM (rx) : ORIGIN = 0x00000000, LENGTH = 32K   /* Flash 起始地址 */
    SHARED_MEM (rwx) : ORIGIN = 0x80000000, LENGTH = 1024K   /* 共享内存区域 */
    LOCAL_MEM (rwx) : ORIGIN = 0x88000000, LENGTH = 8K   /* 本地内存区域 */
    RAM (rwx) : ORIGIN = 0x90000000, LENGTH = 1024K   /* RAM 起始地址 */
}

ENTRY(_start)  /* 入口点为 _start */

SECTIONS {
    /* 代码段放在 ROM */
    .text : {
        *(.text.init)      /* 启动代码优先 */
        *(.text .text.*)   /* 其他代码 */
    } > ROM

    /* 只读数据段 */
    .rodata : {
        *(.rodata .rodata.*)
    } > ROM

    /* 添加GOT表段定义 */
    .got : {
        _got_start = .;
        *(.got .got.*)
        _got_end = .;
    } > RAM AT> ROM

    /* 定义.got段在ROM中的加载地址 */
    _got_load = LOADADDR(.got);

    /* .local 段 - 每个线程的本地数据，映射到共享内存区域 */
    .local : {
        _local_start = .;
        *(.local .local.*)
        _local_end = .;
    } > LOCAL_MEM AT> ROM

    /* 定义 .local 段在 ROM 中的加载地址 */
    _local_load = LOADADDR(.local);
    __per_thread_local_size = 1K;
    __per_thread_local_size_log2 = 10;

    /* 初始化数据段（需从 ROM 拷贝到 RAM） */
    .data : {
        _data_start = .;
        *(.data .data.*)
        _data_end = .;
    } > RAM AT> ROM  /* AT> 表示加载地址在 ROM */

    /* 定义 .data 段在 ROM 中的加载地址 */
    _data_load = LOADADDR(.data);

    /* 添加自定义段定义 */
    /* .shared 段 - 用于线程间共享的数据，映射到专门的共享内存区域 */
    .shared : {
        _shared_start = .;
        *(.shared .shared.*)
        _shared_end = .;
    } > SHARED_MEM AT> ROM

    /* 定义 .shared 段在 ROM 中的加载地址 */
    _shared_load = LOADADDR(.shared);


    /* .bss 段（需在启动代码中清零） */
    .bss : {
        _bss_start = .;
        *(.bss .bss.*)
        *(COMMON)
        _bss_end = .;
    } > RAM

    __stack_pool_end = ORIGIN(RAM) + LENGTH(RAM);
    __per_thread_stack_size = 16K;
    __per_thread_stack_size_log2 = 14;

}