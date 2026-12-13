#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 128;
constexpr int BLOCK_ELEMS = 32; // 2 elements per thread across 16 threads

// Blelloch work-efficient exclusive prefix sum across tiled blocks
__global__ void scan_blelloch_kernel(const int* in, int* out, int n) {
    __shared__ int sdata[BLOCK_ELEMS];

    int tid = (int)threadIdx.x;
    int running_offset = 0;

    for (int base = 0; base < n; base += BLOCK_ELEMS) {
        sdata[2 * tid] = in[base + 2 * tid];
        sdata[2 * tid + 1] = in[base + 2 * tid + 1];

        // Up-sweep (reduction) phase
        int offset = 1;
        for (int d = BLOCK_ELEMS >> 1; d > 0; d >>= 1) {
            __syncthreads();
            if (tid < d) {
                int ai = offset * (2 * tid + 1) - 1;
                int bi = offset * (2 * tid + 2) - 1;
                sdata[bi] += sdata[ai];
            }
            offset <<= 1;
        }

        __syncthreads();
        int block_sum = sdata[BLOCK_ELEMS - 1];
        __syncthreads();
        if (tid == 0) {
            sdata[BLOCK_ELEMS - 1] = 0;
        }

        // Down-sweep phase
        for (int d = 1; d < BLOCK_ELEMS; d <<= 1) {
            offset >>= 1;
            __syncthreads();
            if (tid < d) {
                int ai = offset * (2 * tid + 1) - 1;
                int bi = offset * (2 * tid + 2) - 1;
                int t = sdata[ai];
                sdata[ai] = sdata[bi];
                sdata[bi] += t;
            }
        }

        __syncthreads();
        out[base + 2 * tid] = sdata[2 * tid] + running_offset;
        out[base + 2 * tid + 1] = sdata[2 * tid + 1] + running_offset;
        running_offset += block_sum;
        __syncthreads();
    }
}

int scan_in[N];
int scan_out[N];

int main() {
    printf(">>>>>>> scan_test >>>>>>>\n");
    for (int i = 0; i < N; i++) {
        scan_in[i] = ((i * 7 + 5) % 19) - 9;
        scan_out[i] = 0;
    }

    yavg::launch(dim3(THREAD_NUM), scan_blelloch_kernel, scan_in, scan_out, N);

    int running = 0;
    for (int i = 0; i < N; i++) {
        if (scan_out[i] != running) {
            printf("scan_test FAILED at %d: %d != %d\n", i, scan_out[i], running);
            return 1;
        }
        running += scan_in[i];
    }

    printf("scan_test PASSED (total=%d)\n", running);
    return 0;
}
