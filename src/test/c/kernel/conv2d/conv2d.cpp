#include "yavg.h"
#include "yavg_print.h"

constexpr int H = 16;
constexpr int W = 16;
constexpr int TILE = 4;
constexpr int KSIZE = 3;
constexpr int HALO = KSIZE / 2;
constexpr int STILE = TILE + 2 * HALO;

__global__ void conv2d_kernel(const int* img, const int* filter, int* out, int h, int w) {
    __shared__ int s_tile[STILE][STILE];

    int tx = (int)threadIdx.x;
    int ty = (int)threadIdx.y;
    int tid = ty * TILE + tx;

    for (int tile_y = 0; tile_y < h; tile_y += TILE) {
        for (int tile_x = 0; tile_x < w; tile_x += TILE) {
            // Cooperatively load (TILE + 2) x (TILE + 2) tile with zero-padded halo
            for (int idx = tid; idx < STILE * STILE; idx += TILE * TILE) {
                int sy = idx / STILE;
                int sx = idx % STILE;
                int gy = tile_y + sy - HALO;
                int gx = tile_x + sx - HALO;
                if (gy >= 0 && gy < h && gx >= 0 && gx < w) {
                    s_tile[sy][sx] = img[gy * w + gx];
                } else {
                    s_tile[sy][sx] = 0;
                }
            }
            __syncthreads();

            int acc = 0;
            for (int ky = 0; ky < KSIZE; ky++) {
                for (int kx = 0; kx < KSIZE; kx++) {
                    acc += s_tile[ty + ky][tx + kx] * filter[ky * KSIZE + kx];
                }
            }
            out[(tile_y + ty) * w + (tile_x + tx)] = acc;
            __syncthreads();
        }
    }
}

int img_in[H * W];
int img_out[H * W];
int filter_w[KSIZE * KSIZE] = {
    1, -2,  3,
    0,  5, -1,
    2,  1, -3
};

int main() {
    printf(">>>>>>> conv2d_test >>>>>>>\n");
    for (int y = 0; y < H; y++) {
        for (int x = 0; x < W; x++) {
            img_in[y * W + x] = ((y * 11 + x * 7 + 3) % 31) - 15;
            img_out[y * W + x] = 0;
        }
    }

    yavg::launch(dim3(TILE, TILE), conv2d_kernel, img_in, filter_w, img_out, H, W);

    for (int y = 0; y < H; y++) {
        for (int x = 0; x < W; x++) {
            int expected = 0;
            for (int ky = 0; ky < KSIZE; ky++) {
                for (int kx = 0; kx < KSIZE; kx++) {
                    int gy = y + ky - HALO;
                    int gx = x + kx - HALO;
                    int pixel = (gy >= 0 && gy < H && gx >= 0 && gx < W) ? img_in[gy * W + gx] : 0;
                    expected += pixel * filter_w[ky * KSIZE + kx];
                }
            }
            if (img_out[y * W + x] != expected) {
                printf("conv2d_test FAILED at (%d, %d): %d != %d\n",
                       y, x, img_out[y * W + x], expected);
                return 1;
            }
        }
    }

    printf("conv2d_test PASSED\n");
    return 0;
}
