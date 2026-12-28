#pragma once

#include <stdint.h>

union uart_frame_t {
    volatile uint32_t raw;
    struct {
        volatile uint32_t dataLength    : 3; // bit 0
        uint32_t                        : 5;
        volatile uint32_t parity        : 1; // bit 8
        uint32_t                        : 7;
        volatile uint32_t stop          : 1; // bit 16
        uint32_t                        : 15;
    } bits;
};

struct uart_ctrl_t {
    volatile uint32_t write_data; // wo
    volatile uint32_t status;     // ro: bits[23:16] = tx fifo available, bit[15] = tx busy
    volatile uint32_t clock_divider; // wo
    uart_frame_t frame;           // wo
};

int putchar(char c);
int puts(const char* str);
int putint(int num, int base);
int printf(const char* fmt, ...);
