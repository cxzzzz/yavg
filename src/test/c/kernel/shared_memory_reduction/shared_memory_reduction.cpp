#include "yavg.h"
#include "yavg_print.h"

__global__ void shared_memory_reduction_kernel_v2(const int* d_data, int* d_partial_sums, int n) {
    __shared__ int sdata[THREAD_NUM];
    unsigned int tid = threadIdx.x;

    sdata[tid] = 0;
    for (int i = (int)tid; i < n; i += (int)blockDim.x) {
        sdata[tid] += d_data[i];
    }
    __syncthreads();

    for (unsigned int stride = 1; stride < blockDim.x; stride *= 2) {
        unsigned int index = tid * stride * 2;
        if (index + stride < blockDim.x) {
            sdata[index] += sdata[index + stride];
        }
        __syncthreads();
    }

    if (tid == 0) {
        d_partial_sums[0] = sdata[0];
    }
}

constexpr int N = 256;
int d_data[N];
int d_partial_sums[1];

int main() {
    printf(">>>>>>> shared_memory_reduction_kernel_test >>>>>>>\n");
    for (int i = 0; i < N; i++) {
        d_data[i] = i;
    }
    printf("calcu sum of d_data[0~%d]\n", N - 1);
    int golden_sum = (0 + N - 1) * N / 2;
    printf("golden sum is: %d\n", golden_sum);

    yavg::launch(dim3(13), shared_memory_reduction_kernel_v2, d_data, d_partial_sums, N);

    printf("real sum is: %d\n", d_partial_sums[0]);
    if (d_partial_sums[0] == golden_sum) {
        printf("shared_memory_reduction_kernel_test PASSED\n");
        return 0;
    } else {
        printf("shared_memory_reduction_kernel_test FAILED\n");
        return 1;
    }
}
