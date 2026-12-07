#include "yavg.h"

__local__ dim3 threadIdx;

extern "C" {

dim3 blockDim;
void (*_yavg_launch_fn)(void*);
void* _yavg_launch_args;
unsigned int _yavg_launch_total;
unsigned int _yavg_launch_warps;
unsigned int _yavg_main_sp;

void yavg_init() {
    unsigned int tid = (unsigned int)yavg_thread_id();
    threadIdx.x = tid % blockDim.x;
    threadIdx.y = (tid / blockDim.x) % blockDim.y;
    threadIdx.z = tid / (blockDim.x * blockDim.y);
}

}
