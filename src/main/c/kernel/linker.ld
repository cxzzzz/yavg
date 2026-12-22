/* Unified linker script. Platform MEMORY layout is provided by `platform_mem.ld`. */
INCLUDE platform_mem.ld

ENTRY(_start)

SECTIONS {
    .text : {
        *(.text.init)
        *(.text .text.*)
    } > ROM

    .rodata : {
        *(.rodata .rodata.*)
    } > ROM

    /* C++ global constructor table */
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

    /* Per-thread local/TLS initialization template (LMA in ROM, VMA at LOCAL_MEM base) */
    _local_template_start = ORIGIN(LOCAL_MEM);
    .local.data _local_template_start : {
        _local_data_start = .;
        *(.local.data .local.data.*)
        . = ALIGN(16);
        _local_data_end = .;
    } > LOCAL_MEM AT> ROM
    _local_data_load = LOADADDR(.local.data);

    .local (NOLOAD) : {
        _local_start = .;
        *(.local .local.*)
        *(.local.bss .local.bss.*)
        . = ALIGN(16);
        _local_end = .;
    } > LOCAL_MEM
    _local_template_end = _local_end;
    _local_template_size = SIZEOF(.local.data) + SIZEOF(.local);

    .data : {
        _data_start = .;
        *(.data .data.*)
        . = ALIGN(4);
        _data_end = .;
    } > RAM AT> ROM
    _data_load = LOADADDR(.data);

    /* Per-block shared memory initialization template (LMA in ROM) */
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

    /* Dedicated host main() TLS copy in RAM, isolated from device LOCAL_MEM */
    .main_tls (NOLOAD) : {
        . = ALIGN(16);
        _main_tls_start = .;
        . = . + SIZEOF(.local.data) + SIZEOF(.local);
        . = ALIGN(16);
        _main_tls_end = .;
    } > RAM

    /* Single host main() stack at top of RAM; all kernel thread stacks live in LOCAL_MEM */
    __main_stack_size = DEFINED(__main_stack_size) ? __main_stack_size : 4K;
    __main_stack_top = ORIGIN(RAM) + LENGTH(RAM);

    ASSERT((_shared_template_end - _shared_template_start) <= LENGTH(SHARED_MEM),
           "shared storage exceeds SHARED_MEM")
    ASSERT(_local_template_size < __min_per_thread_local_size,
           "local static storage leaves no room for per-thread stack in LOCAL_MEM")
    ASSERT((__min_per_thread_local_size * __thread_num) <= LENGTH(LOCAL_MEM),
           "LOCAL_MEM too small for hardware thread count")
    ASSERT(((_main_tls_end - ORIGIN(RAM)) + __main_stack_size) <= LENGTH(RAM),
           "RAM sections and main stack overlap")
}
