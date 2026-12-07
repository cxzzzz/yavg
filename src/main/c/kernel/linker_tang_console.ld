/* Tang Console FPGA bring-up memory layout. Keep this in sync with TangConsoleYavgTop params. */
MEMORY {
    ROM (rx) : ORIGIN = 0x00000000, LENGTH = 32K
    SHARED_MEM (rwx) : ORIGIN = 0x80000000, LENGTH = 16K
    LOCAL_MEM (rwx) : ORIGIN = 0x88000000, LENGTH = 64K
    RAM (rwx) : ORIGIN = 0x90000000, LENGTH = 64K
}

__thread_num = 16;
__per_thread_local_size = 1K;
__per_thread_local_size_log2 = 10;
__per_thread_stack_size = 2K;
__per_thread_stack_size_log2 = 11;

ENTRY(_start)

SECTIONS {
    .text : {
        *(.text.init)
        *(.text .text.*)
    } > ROM

    .rodata : {
        *(.rodata .rodata.*)
    } > ROM

    .init_array : {
        . = ALIGN(4);
        __init_array_start = .;
        KEEP(*(SORT_BY_INIT_PRIORITY(.init_array.*) SORT_BY_INIT_PRIORITY(.ctors.*)))
        KEEP(*(.init_array .ctors))
        __init_array_end = .;
    } > ROM

    .got : {
        _got_start = .;
        *(.got .got.*)
        _got_end = .;
    } > RAM AT> ROM
    _got_load = LOADADDR(.got);

    _local_template_start = ORIGIN(LOCAL_MEM);
    .local.data _local_template_start : {
        _local_data_start = .;
        *(.local.data .local.data.*)
        . = ALIGN(4);
        _local_data_end = .;
    } > LOCAL_MEM AT> ROM
    _local_data_load = LOADADDR(.local.data);

    .local (NOLOAD) : {
        _local_start = .;
        *(.local .local.*)
        *(.local.bss .local.bss.*)
        . = ALIGN(4);
        _local_end = .;
    } > LOCAL_MEM
    _local_template_end = _local_end;

    .data : {
        _data_start = .;
        *(.data .data.*)
        _data_end = .;
    } > RAM AT> ROM
    _data_load = LOADADDR(.data);

    _shared_template_start = ORIGIN(SHARED_MEM);
    .shared.data _shared_template_start : {
        _shared_data_start = .;
        *(.shared.data .shared.data.*)
        . = ALIGN(4);
        _shared_data_end = .;
    } > SHARED_MEM AT> ROM
    _shared_data_load = LOADADDR(.shared.data);

    .shared (NOLOAD) : {
        _shared_start = .;
        *(.shared .shared.*)
        *(.shared.bss .shared.bss.*)
        . = ALIGN(4);
        _shared_end = .;
    } > SHARED_MEM
    _shared_template_end = _shared_end;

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
