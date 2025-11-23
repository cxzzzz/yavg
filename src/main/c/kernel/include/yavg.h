#include "yavg_arch.h"

//#define __shared__ __attribute__((address_space(1))) static 
//#define __global__ attribute__((address_space(2))) static 
//#define __global__ __attribute__((section(".global"))) static 
#define __shared__ __attribute__((section(".shared"))) static
#define __local__ __thread __attribute__((section(".local"))) 

typedef struct {
    unsigned int x;
} ThreadIdx;

extern __local__ ThreadIdx threadIdx;

typedef struct {
    unsigned int x;
} BlockDim;

extern BlockDim blockDim;

int yavg_thread_id_in_warp();
int yavg_thread_id();
int yavg_warp_id();

void __syncthreads();

#define LAUNCH_KERNEL(kernel_name, thread_num) \
    BlockDim blockDim = {.x = thread_num}; \
    void main() { kernel_name(); }
