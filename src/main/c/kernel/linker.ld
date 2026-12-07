/* 内存布局（需根据硬件手册调整） */
MEMORY {
    ROM (rx) : ORIGIN = 0x00000000, LENGTH = 32K   /* Flash 起始地址 */
    SHARED_MEM (rwx) : ORIGIN = 0x80000000, LENGTH = 1024K /* 共享内存区域 */
    LOCAL_MEM (rwx) : ORIGIN = 0x88000000, LENGTH = 1024K   /* 本地内存区域 */
    RAM (rwx) : ORIGIN = 0x90000000, LENGTH = 1024K /* RAM 起始地址 */
}

__thread_num = 16;
__per_thread_local_size = 1K;
__per_thread_local_size_log2 = 10;
__per_thread_stack_size = 16K;
__per_thread_stack_size_log2 = 14;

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

    /* C++ 全局构造函数表 */
    .init_array : {
        . = ALIGN(4);
        __init_array_start = .;
        KEEP(*(SORT_BY_INIT_PRIORITY(.init_array.*) SORT_BY_INIT_PRIORITY(.ctors.*)))
        KEEP(*(.init_array .ctors))
        __init_array_end = .;
    } > ROM

    /* 添加GOT表段定义 */
    .got : {
        _got_start = .;
        *(.got .got.*)
        _got_end = .;
    } > RAM AT> ROM

    /* 定义.got段在ROM中的加载地址 */
    _got_load = LOADADDR(.got);

    /* .local.data 段 - 每线程本地数据的初始化模板，LMA 在 ROM */
    _local_template_start = ORIGIN(LOCAL_MEM);
    .local.data _local_template_start : {
        _local_data_start = .;
        *(.local.data .local.data.*)
        . = ALIGN(4);
        _local_data_end = .;
    } > LOCAL_MEM AT> ROM

    _local_data_load = LOADADDR(.local.data);

    /* .local 段 - 每线程本地/TLS scratch，NOLOAD 表示没有 ROM 初值 */
    .local (NOLOAD) : {
        _local_start = .;
        *(.local .local.*)
        *(.local.bss .local.bss.*)
        . = ALIGN(4);
        _local_end = .;
    } > LOCAL_MEM
    _local_template_end = _local_end;

    /* 初始化数据段（需从 ROM 拷贝到 RAM） */
    .data : {
        _data_start = .;
        *(.data .data.*)
        _data_end = .;
    } > RAM AT> ROM  /* AT> 表示加载地址在 ROM */

    /* 定义 .data 段在 ROM 中的加载地址 */
    _data_load = LOADADDR(.data);

    /* .shared.data 段 - shared memory 的初始化模板，LMA 在 ROM */
    _shared_template_start = ORIGIN(SHARED_MEM);
    .shared.data _shared_template_start : {
        _shared_data_start = .;
        *(.shared.data .shared.data.*)
        . = ALIGN(4);
        _shared_data_end = .;
    } > SHARED_MEM AT> ROM

    _shared_data_load = LOADADDR(.shared.data);

    /* .shared 段 - block 内共享 scratch，NOLOAD 表示没有 ROM 初值 */
    .shared (NOLOAD) : {
        _shared_start = .;
        *(.shared .shared.*)
        *(.shared.bss .shared.bss.*)
        . = ALIGN(4);
        _shared_end = .;
    } > SHARED_MEM
    _shared_template_end = _shared_end;


    /* .bss 段（需在启动代码中清零） */
    .bss : {
        _bss_start = .;
        *(.bss .bss.*)
        *(COMMON)
        _bss_end = .;
    } > RAM

    __stack_pool_end = ORIGIN(RAM) + LENGTH(RAM);

    ASSERT((_shared_template_end - _shared_template_start) <= LENGTH(SHARED_MEM),
           "shared storage exceeds SHARED_MEM")
    ASSERT((_local_template_end - _local_template_start) <= __per_thread_local_size,
           "local static storage exceeds per-thread local size")
    ASSERT((__per_thread_local_size * __thread_num) <= LENGTH(LOCAL_MEM),
           "LOCAL_MEM too small for per-thread local storage")
    ASSERT(((_bss_end - ORIGIN(RAM)) + (__per_thread_stack_size * __thread_num)) <= LENGTH(RAM),
           "RAM sections and per-thread stacks overlap")

}
