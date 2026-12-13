#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 64;

__global__ void bitonic_sort_kernel(int* data) {
    __shared__ int sdata[N];
    int tid = (int)threadIdx.x;
    int bdim = (int)blockDim.x;

    for (int i = tid; i < N; i += bdim) {
        sdata[i] = data[i];
    }
    __syncthreads();

    for (int k = 2; k <= N; k <<= 1) {
        for (int j = k >> 1; j > 0; j >>= 1) {
            for (int p = tid; p < (N >> 1); p += bdim) {
                int low = p & (j - 1);
                int high = p & ~(j - 1);
                int idx = (high << 1) | low;
                int partner = idx + j;
                bool ascending = (idx & k) == 0;

                int a = sdata[idx];
                int b = sdata[partner];
                if ((ascending && a > b) || (!ascending && a < b)) {
                    sdata[idx] = b;
                    sdata[partner] = a;
                }
            }
            __syncthreads();
        }
    }

    for (int i = tid; i < N; i += bdim) {
        data[i] = sdata[i];
    }
}

int sort_data[N];
int golden[N];

int main() {
    printf(">>>>>>> bitonic_sort_test >>>>>>>\n");

    unsigned int seed = 0x2468ACE1u;
    for (int i = 0; i < N; i++) {
        seed = seed * 1664525u + 1013904223u;
        int v = (int)((seed >> 16) % 201) - 100;
        sort_data[i] = v;
        golden[i] = v;
    }

    // Simple reference sort
    for (int i = 1; i < N; i++) {
        int key = golden[i];
        int j = i - 1;
        while (j >= 0 && golden[j] > key) {
            golden[j + 1] = golden[j];
            j--;
        }
        golden[j + 1] = key;
    }

    yavg::launch(dim3(THREAD_NUM), bitonic_sort_kernel, sort_data);

    for (int i = 0; i < N; i++) {
        if (sort_data[i] != golden[i]) {
            printf("bitonic_sort_test FAILED at %d: %d != %d\n", i, sort_data[i], golden[i]);
            return 1;
        }
    }

    printf("bitonic_sort_test PASSED (min=%d, max=%d)\n", sort_data[0], sort_data[N - 1]);
    return 0;
}
