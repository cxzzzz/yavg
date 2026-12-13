#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 128;
constexpr int BLOCK_ELEMS = THREAD_NUM * 2; // 2 elements per thread

template <int Size>
struct IntArray {
    int data[Size];
};

struct ScanGolden {
    int out[N];
    int total;
};

constexpr IntArray<N> make_in() {
    IntArray<N> arr{};
    for (int i = 0; i < N; i++) {
        arr.data[i] = ((i * 7 + 5) % 19) - 9;
    }
    return arr;
}

constexpr ScanGolden make_golden(const IntArray<N>& in) {
    ScanGolden g{};
    int running = 0;
    for (int i = 0; i < N; i++) {
        g.out[i] = running;
        running += in.data[i];
    }
    g.total = running;
    return g;
}

constexpr IntArray<N> SCAN_IN = make_in();
constexpr ScanGolden GOLDEN = make_golden(SCAN_IN);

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

int scan_out[N];

int main() {
    printf(">>>>>>> scan_test >>>>>>>\n");

    yavg::launch(dim3(THREAD_NUM), scan_blelloch_kernel, SCAN_IN.data, scan_out, N);

    for (int i = 0; i < N; i++) {
        if (scan_out[i] != GOLDEN.out[i]) {
            printf("scan_test FAILED at %d: %d != %d\n", i, scan_out[i], GOLDEN.out[i]);
            return 1;
        }
    }

    printf("scan_test PASSED (total=%d)\n", GOLDEN.total);
    return 0;
}
