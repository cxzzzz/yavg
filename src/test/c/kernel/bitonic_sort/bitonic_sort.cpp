#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 64;

template <int Size>
struct IntArray {
    int data[Size];
};

constexpr IntArray<N> make_init() {
    IntArray<N> arr{};
    unsigned int seed = 0x2468ACE1u;
    for (int i = 0; i < N; i++) {
        seed = seed * 1664525u + 1013904223u;
        arr.data[i] = (int)((seed >> 16) % 201) - 100;
    }
    return arr;
}

constexpr IntArray<N> make_golden(IntArray<N> arr) {
    for (int i = 1; i < N; i++) {
        int key = arr.data[i];
        int j = i - 1;
        while (j >= 0 && arr.data[j] > key) {
            arr.data[j + 1] = arr.data[j];
            j--;
        }
        arr.data[j + 1] = key;
    }
    return arr;
}

constexpr IntArray<N> INIT_DATA = make_init();
constexpr IntArray<N> GOLDEN = make_golden(INIT_DATA);

__global__ void bitonic_sort_kernel(const int* in, int* out) {
    __shared__ int sdata[N];
    int tid = (int)threadIdx.x;
    int bdim = (int)blockDim.x;

    for (int i = tid; i < N; i += bdim) {
        sdata[i] = in[i];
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
        out[i] = sdata[i];
    }
}

int sort_out[N];

int main() {
    printf(">>>>>>> bitonic_sort_test >>>>>>>\n");

    yavg::launch(dim3(THREAD_NUM), bitonic_sort_kernel, INIT_DATA.data, sort_out);

    for (int i = 0; i < N; i++) {
        if (sort_out[i] != GOLDEN.data[i]) {
            printf("bitonic_sort_test FAILED at %d: %d != %d\n", i, sort_out[i], GOLDEN.data[i]);
            return 1;
        }
    }

    printf("bitonic_sort_test PASSED (min=%d, max=%d)\n", sort_out[0], sort_out[N - 1]);
    return 0;
}
