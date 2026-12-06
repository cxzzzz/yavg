#include "yavg_arch.h"

//#define __shared__ __attribute__((address_space(1))) static 
//#define __global__ attribute__((address_space(2))) static 
//#define __global__ __attribute__((section(".global"))) static 
#define __shared__ __attribute__((section(".shared"))) static
#define __local__ __thread __attribute__((section(".local"))) 
#define __global__
#define __device__ static inline __attribute__((always_inline))

typedef struct {
    unsigned int x, y, z;
} dim3;

extern __local__ dim3 threadIdx;
extern dim3 blockDim;

int yavg_thread_id_in_warp();
int yavg_thread_id();
int yavg_warp_id();

void __syncthreads();

#define LAUNCH_KERNEL(kernel_name, block_dim) \
    dim3 blockDim = block_dim; \
    void main() { kernel_name(); }
