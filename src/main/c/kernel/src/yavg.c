#include "yavg.h"
#include "yavg_arch.h"

#define STR_HELPER(x) #x
#define TO_STR(x) STR_HELPER(x)

__local__ dim3 threadIdx;

inline int yavg_thread_id_in_warp(){
    int result;
    asm volatile (
        "csrr %[out], " TO_STR(CSR_THREADID_IN_WARP)
        : [out] "=r" (result)        
        : 
    );
    return result;
}

inline int yavg_thread_id(){
    int result;
    asm volatile (
        "csrr %[out], " TO_STR(CSR_THREADID)
        : [out] "=r" (result)         
        : 
    );
    return result;
}

inline int yavg_warp_id(){
    int result;
    asm volatile (
        "csrr %[out], " TO_STR(CSR_WARPID)
        : [out] "=r" (result)         
        : 
    );
    return result;
}

static inline void yavg_barrier(int barrier_id, int warp_num){
    asm volatile (
        ".insn r " TO_STR(OPC_CUSTOM0) ", " TO_STR(F3_BAR) ", " TO_STR(F7_BAR) ", x0, %[barrier_id], %[warp_num]"
        :
        : [barrier_id] "r" (barrier_id), [warp_num] "r" (warp_num)
        : "memory"
    );
}

void yavg_init(){
    int threadId = yavg_thread_id();
    threadIdx.x = threadId % blockDim.x;
    threadIdx.y = (threadId / blockDim.x) % blockDim.y;
    threadIdx.z = threadId / (blockDim.x * blockDim.y);
}

inline void __syncthreads(){
    asm volatile (
        "fence iorw, iorw" ::: "memory"
    );
    int activeWarpNum = (blockDim.x * blockDim.y * blockDim.z + THREAD_NUM_PER_WARP - 1) >> LOG2_THREAD_NUM_PER_WARP;
    yavg_barrier(0, activeWarpNum);
}