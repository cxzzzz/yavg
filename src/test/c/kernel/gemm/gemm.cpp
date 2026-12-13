#include "yavg.h"
#include "yavg_print.h"

constexpr int N = 16;
constexpr int TILE = 4;

__global__ void gemm_tiled_kernel(const int* A, const int* B, int* C, int n) {
    __shared__ int As[TILE][TILE];
    __shared__ int Bs[TILE][TILE];

    int tx = (int)threadIdx.x;
    int ty = (int)threadIdx.y;

    for (int tile_row = 0; tile_row < n; tile_row += TILE) {
        int row = tile_row + ty;
        for (int tile_col = 0; tile_col < n; tile_col += TILE) {
            int col = tile_col + tx;
            int acc = 0;

            for (int k_base = 0; k_base < n; k_base += TILE) {
                As[ty][tx] = A[row * n + (k_base + tx)];
                Bs[ty][tx] = B[(k_base + ty) * n + col];
                __syncthreads();

                for (int k = 0; k < TILE; k++) {
                    acc += As[ty][k] * Bs[k][tx];
                }
                __syncthreads();
            }

            C[row * n + col] = acc;
        }
    }
}

int A[N * N];
int B[N * N];
int C[N * N];

int main() {
    printf(">>>>>>> gemm_test >>>>>>>\n");
    for (int i = 0; i < N; i++) {
        for (int j = 0; j < N; j++) {
            A[i * N + j] = ((i * 3 + j * 5) % 17) - 8;
            B[i * N + j] = ((i * 7 - j * 2 + 13) % 19) - 9;
            C[i * N + j] = 0;
        }
    }

    yavg::launch(dim3(TILE, TILE), gemm_tiled_kernel, A, B, C, N);

    for (int i = 0; i < N; i++) {
        for (int j = 0; j < N; j++) {
            int expected = 0;
            for (int k = 0; k < N; k++) {
                expected += A[i * N + k] * B[k * N + j];
            }
            if (C[i * N + j] != expected) {
                printf("gemm_test FAILED at (%d, %d): %d != %d\n",
                       i, j, C[i * N + j], expected);
                return 1;
            }
        }
    }

    printf("gemm_test PASSED\n");
    return 0;
}
