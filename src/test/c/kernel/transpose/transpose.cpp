#include "yavg.h"
#include "yavg_print.h"

constexpr int TILE_DIM = 3;

__device__ void transpose_tile(int start_x, int start_y, int* odata, const int* idata,
                               int width, int height) {
    __shared__ int tile[TILE_DIM][TILE_DIM + 1];
    int x = start_x + threadIdx.x;
    int y = start_y + threadIdx.y;

    if (x < width && y < height) {
        tile[threadIdx.y][threadIdx.x] = idata[y * width + x];
    }
    __syncthreads();

    x = start_y + threadIdx.x;
    y = start_x + threadIdx.y;
    if (x < height && y < width) {
        odata[y * height + x] = tile[threadIdx.x][threadIdx.y];
    }
    __syncthreads();
}

__global__ void transpose_kernel(int* odata, const int* idata, int width, int height) {
    for (int start_x = 0; start_x < width; start_x += TILE_DIM) {
        for (int start_y = 0; start_y < height; start_y += TILE_DIM) {
            transpose_tile(start_x, start_y, odata, idata, width, height);
        }
    }
}

constexpr int WIDTH = 10;
constexpr int HEIGHT = 10;
int A[WIDTH][HEIGHT], B[HEIGHT][WIDTH];

int main() {
    dim3 block(TILE_DIM, TILE_DIM);
    printf(">>>>>>> transpose_test >>>>>>>\n");
    printf("blockDim.x = %d, blockDim.y = %d\n", block.x, block.y);
    for (int i = 0; i < WIDTH; i++) {
        for (int j = 0; j < HEIGHT; j++) {
            A[i][j] = i * HEIGHT + j;
        }
    }

    yavg::launch(block, transpose_kernel, &B[0][0], &A[0][0], WIDTH, HEIGHT);

    for (int i = 0; i < HEIGHT; i++) {
        for (int j = 0; j < WIDTH; j++) {
            if (B[i][j] != A[j][i]) {
                printf("transpose_test FAILED at index %d, %d: %d != %d\n",
                       i, j, B[i][j], A[j][i]);
                return 1;
            }
        }
    }
    printf("transpose_test PASSED\n");
    return 0;
}
