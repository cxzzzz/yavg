#include "yavg_print.h"

/*
int putchar(char c){
    volatile char* a = (char *)0xfe000000;
    *a = c;
    return (int)c;
}

int puts(const char* str){
    while(*str){
        putchar(*str++);
    }
    return 0;
}


// 数字转字符串（支持不同进制）
static int num_to_str(char* buf, unsigned long num, int base, int uppercase) {
    const char* digits = uppercase ? "0123456789ABCDEF" : "0123456789abcdef";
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

// 输出指定数量的字符
static int repeat_char(char c, int count) {
    int printed = 0;
    while (count-- > 0) {
        putchar_impl(c);
        printed++;
    }
    return printed;
}

// 格式化参数结构
typedef struct {
    int left_align;     // 左对齐标志 '-'
    int show_sign;      // 显示正号标志 '+'
    int space_sign;     // 空格标志 ' '
    int zero_pad;       // 零填充标志 '0'
    int alternate;      // 替代格式标志 '#'
    int width;          // 字段宽度
    int precision;      // 精度
} format_flags;

// 解析格式字符串
static const char* parse_flags(const char* fmt, format_flags* flags, va_list* args) {
    memset(flags, 0, sizeof(*flags));
    flags->precision = -1;
    
    // 解析标志
    while (1) {
        switch (*fmt) {
            case '-': flags->left_align = 1; fmt++; break;
            case '+': flags->show_sign = 1; fmt++; break;
            case ' ': flags->space_sign = 1; fmt++; break;
            case '0': flags->zero_pad = 1; fmt++; break;
            case '#': flags->alternate = 1; fmt++; break;
            default: goto parse_width;
        }
    }
    
parse_width:
    // 解析宽度
    if (*fmt == '*') {
        flags->width = va_arg(*args, int);
        fmt++;
    } else {
        while (*fmt >= '0' && *fmt <= '9') {
            flags->width = flags->width * 10 + (*fmt - '0');
            fmt++;
        }
    }
    
    // 解析精度
    if (*fmt == '.') {
        fmt++;
        flags->precision = 0;
        if (*fmt == '*') {
            flags->precision = va_arg(*args, int);
            fmt++;
        } else {
            while (*fmt >= '0' && *fmt <= '9') {
                flags->precision = flags->precision * 10 + (*fmt - '0');
                fmt++;
            }
        }
    }
    
    return fmt;
}

// 格式化整数输出
static int print_int(long num, format_flags* flags, int base, int uppercase, char specifier) {
    char buffer[32];
    char prefix[3] = {0};
    int prefix_len = 0;
    int num_len;
    int printed = 0;
    int is_negative = 0;
    
    // 处理负数
    if (num < 0 && (specifier == 'd' || specifier == 'i')) {
        is_negative = 1;
        num = -num;
    }
    
    // 转换数字
    num_len = num_to_str(buffer, (unsigned long)num, base, uppercase);
    
    // 构建前缀
    if (is_negative) {
        prefix[prefix_len++] = '-';
    } else if (flags->show_sign) {
        prefix[prefix_len++] = '+';
    } else if (flags->space_sign) {
        prefix[prefix_len++] = ' ';
    }
    
    // 添加进制前缀
    if (flags->alternate && num != 0) {
        if (base == 8 && buffer[0] != '0') {
            prefix[prefix_len++] = '0';
        } else if (base == 16) {
            prefix[prefix_len++] = '0';
            prefix[prefix_len++] = uppercase ? 'X' : 'x';
        }
    }
    
    // 处理精度（数字最小位数）
    int zeros_needed = 0;
    if (flags->precision > num_len) {
        zeros_needed = flags->precision - num_len;
    }
    
    // 计算总长度
    int total_len = prefix_len + zeros_needed + num_len;
    
    // 左填充
    if (!flags->left_align && flags->width > total_len) {
        char pad_char = (flags->zero_pad && flags->precision < 0) ? '0' : ' ';
        if (pad_char == '0') {
            // 零填充：先输出前缀，再填充零
            printed += puts_impl(prefix);
            printed += repeat_char('0', flags->width - total_len);
        } else {
            // 空格填充：先填充空格，再输出前缀
            printed += repeat_char(' ', flags->width - total_len);
            printed += puts_impl(prefix);
        }
    } else {
        printed += puts_impl(prefix);
    }
    
    // 输出精度要求的前导零
    printed += repeat_char('0', zeros_needed);
    
    // 输出数字
    printed += puts_impl(buffer);
    
    // 右填充
    if (flags->left_align && flags->width > total_len) {
        printed += repeat_char(' ', flags->width - total_len);
    }
    
    return printed;
}

// 格式化字符串输出
static int print_string(const char* str, format_flags* flags) {
    int printed = 0;
    int len;
    
    if (!str) str = "(null)";
    
    len = strlen(str);
    
    // 应用精度限制
    if (flags->precision >= 0 && flags->precision < len) {
        len = flags->precision;
    }
    
    // 左填充
    if (!flags->left_align && flags->width > len) {
        printed += repeat_char(' ', flags->width - len);
    }
    
    // 输出字符串
    for (int i = 0; i < len; i++) {
        putchar_impl(str[i]);
        printed++;
    }
    
    // 右填充
    if (flags->left_align && flags->width > len) {
        printed += repeat_char(' ', flags->width - len);
    }
    
    return printed;
}

// 主要的 printf 实现
int my_printf(const char * fmt, ...) {
    va_list args;
    va_start(args, fmt);
    
    int printed = 0;
    format_flags flags;
    
    while (*fmt) {
        if (*fmt != '%') {
            putchar_impl(*fmt);
            printed++;
            fmt++;
            continue;
        }
        
        fmt++; // 跳过 '%'
        
        // 处理 %%
        if (*fmt == '%') {
            putchar_impl('%');
            printed++;
            fmt++;
            continue;
        }
        
        // 解析格式标志
        fmt = parse_flags(fmt, &flags, &args);
        
        // 处理格式说明符
        switch (*fmt) {
            case 'd':
            case 'i':
                printed += print_int(va_arg(args, int), &flags, 10, 0, *fmt);
                break;
                
            case 'u':
                printed += print_int(va_arg(args, unsigned int), &flags, 10, 0, *fmt);
                break;
                
            case 'o':
                printed += print_int(va_arg(args, unsigned int), &flags, 8, 0, *fmt);
                break;
                
            case 'x':
                printed += print_int(va_arg(args, unsigned int), &flags, 16, 0, *fmt);
                break;
                
            case 'X':
                printed += print_int(va_arg(args, unsigned int), &flags, 16, 1, *fmt);
                break;
                
            case 'c': {
                char c = (char)va_arg(args, int);
                if (!flags.left_align && flags.width > 1) {
                    printed += repeat_char(' ', flags.width - 1);
                }
                putchar_impl(c);
                printed++;
                if (flags.left_align && flags.width > 1) {
                    printed += repeat_char(' ', flags.width - 1);
                }
                break;
            }
            
            case 's':
                printed += print_string(va_arg(args, const char*), &flags);
                break;
                
            case 'p': {
                void* ptr = va_arg(args, void*);
                flags.alternate = 1; // 强制显示 0x 前缀
                printed += print_int((unsigned long)ptr, &flags, 16, 0, 'x');
                break;
            }
            
            default:
                // 未知格式符，直接输出
                putchar_impl(*fmt);
                printed++;
                break;
        }
        
        fmt++;
    }
    
    va_end(args);
    return printed;
}

// 使用示例
int main() {
    my_printf("Hello, %s!\n", "World");
    my_printf("Number: %d, Hex: %x, Octal: %#o\n", 255, 255, 255);
    my_printf("Padded: '%10s' '%-10s'\n", "test", "test");
    my_printf("Zero-padded: %08d\n", 42);
    my_printf("Precision: %.3d, %.5s\n", 7, "abcdefg");
    my_printf("Pointer: %p\n", main);
    my_printf("Character: %c, Width: %5c\n", 'A', 'B');
    
    return 0;
}
*/