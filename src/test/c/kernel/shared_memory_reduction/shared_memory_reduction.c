#include "yavg.h"
#include "yavg_print.h"

__device__ void shared_memory_reduction_kernel(int* d_data, int* d_partial_sums, int n) {
    __shared__ int sdata[THREAD_NUM];
    int tid = threadIdx.x;

    sdata[tid] = 0;
    for(int i=tid;i<n;i+=blockDim.x){
        sdata[tid] += d_data[i];
    }
    __syncthreads();
    for (unsigned int s = blockDim.x / 2; s > 0; s >>= 1) {
        if (tid < s && tid + s < blockDim.x) {
            sdata[tid] += sdata[tid + s];
        }
        __syncthreads();
    }
    if (tid == 0) {
        d_partial_sums[0] = sdata[0];
    }
}

__device__ void shared_memory_reduction_kernel_v2(int* d_data, int* d_partial_sums, int n) {
    __shared__ int sdata[THREAD_NUM];
    int tid = threadIdx.x;

    sdata[tid] = 0;
    for(int i = tid; i < n; i += blockDim.x) {
        sdata[tid] += d_data[i];
    }
    __syncthreads();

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
__global__ void shared_memory_reduction_kernel_test(){
    int sum = 0;
    if(threadIdx.x == 0){
        printf(">>>>>>> shared_memory_reduction_kernel_test >>>>>>>\n");
        for(int i=0;i<n;i++){
            d_data[i] = i;
        }
        printf("calcu sum of d_data[0~%d]\n",n-1);
        sum = (0+n-1)*n/2;
        printf("golden sum is: %d\n",sum);
    }     
    __syncthreads();
    shared_memory_reduction_kernel_v2(d_data, d_partial_sums, n);
    __syncthreads();
    if(threadIdx.x == 0){
        printf("real sum is: %d\n",d_partial_sums[0]);

        if(d_partial_sums[0] == sum){
            printf("shared_memory_reduction_kernel_test PASSED\n");
        }else{
            printf("shared_memory_reduction_kernel_test FAILED\n");
        }
    }
}

LAUNCH_KERNEL(shared_memory_reduction_kernel_test, ((dim3){13,1,1}))
