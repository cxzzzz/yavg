#include "yavg_arch.h"
#include "yavg_print.h"
#include "stdarg.h"

uart_ctrl_t* uart = (uart_ctrl_t*)UART_BASE_ADDR;

int putchar(char c){
    //while(uart->write_fifo_available==0);
    uart->write_data = c;
    return (int)c;
}

int puts(const char* str){
    while(*str){
        putchar(*str++);
    }
    return 0;
}


// 简单的数字转字符串函数
static int num_to_str(char* buf, unsigned long num, int base) {
    const char* digits = "0123456789abcdef";
    char temp[32];
    int i = 0, j = 0;
    
    if (num == 0) {
        buf[0] = '0';
        buf[1] = '\0';
        return 1;
    }
    
    // 转换数字
    while (num > 0) {
        temp[i++] = digits[num % base];
        num /= base;
    }
    
    // 反转字符串
    while (i > 0) {
        buf[j++] = temp[--i];
    }
    buf[j] = '\0';
    
    return j;
}

// 简单的 printf 实现
int printf(const char *fmt, ...) {
    va_list args;
    va_start(args, fmt);
    
    int printed = 0;

    while (*fmt) {
        if (*fmt != '%') {
            putchar(*fmt);
            printed++;
            fmt++;
            continue;
        }
        
        fmt++; // 跳过 '%'
        
        // 处理 %%
        if (*fmt == '%') {
            putchar('%');
            printed++;
            fmt++;
            continue;
        }

        // 处理格式说明符
        if (*fmt == 'd' || *fmt == 'i') {
            int num = va_arg(args, int);
            if (num < 0) {
                putchar('-');
                printed++;
                num = -num;
            }
            char buf[32];
            int len = num_to_str(buf, (unsigned long)num, 10);
            for (int i = 0; i < len; i++) {
                putchar(buf[i]);
                printed++;
            }
        }
        else if (*fmt == 'u') {
            unsigned int num = va_arg(args, unsigned int);
            char buf[32];
            int len = num_to_str(buf, (unsigned long)num, 10);
            for (int i = 0; i < len; i++) {
                putchar(buf[i]);
                printed++;
            }
        } 
        else if (*fmt == 'x') {
            unsigned int num = va_arg(args, unsigned int);
            char buf[32];
            int len = num_to_str(buf, (unsigned long)num, 16);
            for (int i = 0; i < len; i++) {
                putchar(buf[i]);
                printed++;
            }
        }
        else if (*fmt == 'c') {
            char c = (char)va_arg(args, int);
            putchar(c);
            printed++;
        }
        else if (*fmt == 's') {
            const char* str = va_arg(args, const char*);
            if (!str) str = "(null)";
            while (*str) {
                putchar(*str++);
                printed++;
            }
        }
        else  if (*fmt == 'p') {
            void* ptr = va_arg(args, void*);
            putchar('0');
            putchar('x');
            printed += 2;
            char buf[32];
            int len = num_to_str(buf, (unsigned long)ptr, 16);
            for (int i = 0; i < len; i++) {
                putchar(buf[i]);
                printed++;
            }
        }
        else {
            // 未知格式符，直接输出
            putchar(*fmt);
            printed++;
        }
        
        fmt++;
    }
    
    va_end(args);
    return printed;
}

int putint(int num, int base) {
    char buf[32];
    int len = num_to_str(buf, num, base);
    return puts(buf);
}
