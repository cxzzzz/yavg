#include <stdint.h>

typedef union {
    volatile uint32_t raw;
    struct {
        volatile uint32_t dataLength    : 3; //bit 0
        volatile uint32_t               : 5;
        volatile uint32_t parity        : 1; //bit 8
        volatile uint32_t               : 7;
        volatile uint32_t stop          : 1; //bit 16
        volatile uint32_t               : 15;
    } bits;
} uart_frame_t;

typedef struct {
    volatile uint32_t write_data;       //wo
    volatile uint32_t write_fifo_available;     //ro
    volatile uint32_t clock_divider;    //wo
    uart_frame_t frame;                 //wo
} uart_ctrl_t;

int putchar(char c);
int puts(const char *str);
int putint(int num, int base);
int printf(const char *fmt, ...);
