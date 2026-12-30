#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 16;
constexpr int TILE_X = THREAD_NUM_PER_WARP;
constexpr int TILE_Y = WARP_NUM;
constexpr int K_TILE = (TILE_X < TILE_Y) ? TILE_X : TILE_Y;

template <int Size>
struct IntArray {
    int data[Size];
};

constexpr IntArray<N * N> make_a() {
    IntArray<N * N> arr{};
    for (int i = 0; i < N; i++) {
        for (int j = 0; j < N; j++) {
            arr.data[i * N + j] = ((i * 3 + j * 5) % 17) - 8;
        }
    }
    return arr;
}

constexpr IntArray<N * N> make_b() {
    IntArray<N * N> arr{};
    for (int i = 0; i < N; i++) {
        for (int j = 0; j < N; j++) {
            arr.data[i * N + j] = ((i * 7 - j * 2 + 13) % 19) - 9;
        }
    }
    return arr;
}

constexpr IntArray<N * N> make_golden(const IntArray<N * N>& a, const IntArray<N * N>& b) {
    IntArray<N * N> arr{};
    for (int i = 0; i < N; i++) {
        for (int j = 0; j < N; j++) {
            int acc = 0;
            for (int k = 0; k < N; k++) {
                acc += a.data[i * N + k] * b.data[k * N + j];
            }
            arr.data[i * N + j] = acc;
        }
    }
    return arr;
}

constexpr IntArray<N * N> A = make_a();
constexpr IntArray<N * N> B = make_b();
constexpr IntArray<N * N> GOLDEN = make_golden(A, B);

__global__ void gemm_tiled_kernel(const int* a, const int* b, int* c, int n) {
    __shared__ int As[TILE_Y][K_TILE];
    __shared__ int Bs[K_TILE][TILE_X];

    int tx = (int)threadIdx.x;
    int ty = (int)threadIdx.y;

    for (int tile_row = 0; tile_row < n; tile_row += TILE_Y) {
        int row = tile_row + ty;
        for (int tile_col = 0; tile_col < n; tile_col += TILE_X) {
            int col = tile_col + tx;
            int acc = 0;

            for (int k_base = 0; k_base < n; k_base += K_TILE) {
                if (tx < K_TILE) {
                    As[ty][tx] = a[row * n + (k_base + tx)];
                }
                if (ty < K_TILE) {
                    Bs[ty][tx] = b[(k_base + ty) * n + col];
                }
                __syncthreads();

                for (int k = 0; k < K_TILE; k++) {
                    acc += As[ty][k] * Bs[k][tx];
                }
                __syncthreads();
            }

            c[row * n + col] = acc;
        }
    }
}

int C[N * N];

int main() {
    printf(">>>>>>> gemm_test >>>>>>>\n");

    yavg::launch(dim3(TILE_X, TILE_Y), gemm_tiled_kernel, A.data, B.data, C, N);

    for (int i = 0; i < N * N; i++) {
        if (C[i] != GOLDEN.data[i]) {
            printf("gemm_test FAILED at (%d, %d): %d != %d\n",
                   i / N, i % N, C[i], GOLDEN.data[i]);
            return 1;
        }
    }

    printf("gemm_test PASSED\n");
    return 0;
}
