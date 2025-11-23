#include "yavg.h"


int putchar(char c){
    volatile char* a = (char *)0xfe000000;
    *a = c;
    return (int)c;
}

int printk_hex(int hex){
    char* str = "0123456789abcdef";
    putchar(str[(hex >> 28)&0xf]);
    putchar(str[(hex >> 24)&0xf]);
    putchar(str[(hex >> 20)&0xf]);
    putchar(str[(hex >> 16)&0xf]);
    putchar(str[(hex >> 12)&0xf]);
    putchar(str[(hex >> 8)&0xf]);
    putchar(str[(hex >> 4)&0xf]);
    putchar(str[(hex)&0xf]);
    return 0;
}

int printk(char* str){
    while(*str){
        putchar(*str++);
    }
    return 0;
}


void shared_memory_reduction_kernel(int* d_data, int* d_partial_sums, int n) {
    // 1. 声明共享内存数组
    __shared__ int sdata[THREAD_NUM];
    int tid = threadIdx.x;

    sdata[tid] = 0;
    for(int i=tid;i<n;i+=blockDim.x){
        sdata[tid] += d_data[i];
    }
    __syncthreads();
    //// 4. 在共享内存中进行树状规约
    for (unsigned int s = blockDim.x / 2; s > 0; s >>= 1) {
        if (tid < s && tid + s < blockDim.x) {
            sdata[tid] += sdata[tid + s];
        }
        // 每次迭代后都需要同步，确保所有线程完成本轮计算
        __syncthreads();
    }
    //// 5. 将当前块的计算结果写回全局内存
    //// 只有每个块的第一个线程 (tid=0) 负责写入
    if (tid == 0) {
        d_partial_sums[0] = sdata[0];
    }
}

void shared_memory_reduction_kernel_v2(int* d_data, int* d_partial_sums, int n) {
    __shared__ int sdata[THREAD_NUM];
    int tid = threadIdx.x;

    // 初始化
    sdata[tid] = 0;
    for(int i = tid; i < n; i += blockDim.x) {
        sdata[tid] += d_data[i];
    }
    __syncthreads();

    // 简单的顺序规约（适用于任意线程数）
    for (int stride = 1; stride < blockDim.x; stride *= 2) {
        int index = tid * stride * 2;
        if (index + stride < blockDim.x) {
            sdata[index] += sdata[index + stride];
        }
        __syncthreads();
    }

    if (tid == 0) {
        d_partial_sums[0] = sdata[0];
    }
}


int n = 256;
int d_data[256];
int d_partial_sums[1];
void shared_memory_reduction_kernel_test(){
    int sum = 0;
    if(threadIdx.x == 0){
        printk(">>>>>>> shared_memory_reduction_kernel_test >>>>>>>\n");
        for(int i=0;i<n;i++){
            d_data[i] = i;
        }
        printk("calcu sum of d_data[0~n-1]\n");
        printk("golden sum is: ");
        sum = (0+n-1)*n/2;
        printk_hex(sum);
        printk("\n");
    }     
    __syncthreads();
    shared_memory_reduction_kernel_v2(d_data, d_partial_sums, n);
    __syncthreads();
    if(threadIdx.x == 0){
        printk("real sum is: ");
        printk_hex(d_partial_sums[0]);
        printk("\n");

        if(d_partial_sums[0] == sum){
            printk("shared_memory_reduction_kernel_test PASSED\n");
        }else{
            printk("shared_memory_reduction_kernel_test FAILED\n");
        }
    }
}

LAUNCH_KERNEL(shared_memory_reduction_kernel_test, 13)
