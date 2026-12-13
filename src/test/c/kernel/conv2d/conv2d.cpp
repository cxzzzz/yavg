#include "yavg.h"
#include "yavg_print.h"

constexpr int H = 16;
constexpr int W = 16;
constexpr int TILE_X = THREAD_NUM_PER_WARP;
constexpr int TILE_Y = WARP_NUM;
constexpr int KSIZE = 3;
constexpr int HALO = KSIZE / 2;
constexpr int STILE_X = TILE_X + 2 * HALO;
constexpr int STILE_Y = TILE_Y + 2 * HALO;

template <int Size>
struct IntArray {
    int data[Size];
};

constexpr IntArray<KSIZE * KSIZE> FILTER_W = {{
    1, -2,  3,
    0,  5, -1,
    2,  1, -3
}};

constexpr IntArray<H * W> make_img() {
    IntArray<H * W> arr{};
    for (int y = 0; y < H; y++) {
        for (int x = 0; x < W; x++) {
            arr.data[y * W + x] = ((y * 11 + x * 7 + 3) % 31) - 15;
        }
    }
    return arr;
}

constexpr IntArray<H * W> make_golden(const IntArray<H * W>& img, const IntArray<KSIZE * KSIZE>& flt) {
    IntArray<H * W> arr{};
    for (int y = 0; y < H; y++) {
        for (int x = 0; x < W; x++) {
            int acc = 0;
            for (int ky = 0; ky < KSIZE; ky++) {
                for (int kx = 0; kx < KSIZE; kx++) {
                    int gy = y + ky - HALO;
                    int gx = x + kx - HALO;
                    int pixel = (gy >= 0 && gy < H && gx >= 0 && gx < W) ? img.data[gy * W + gx] : 0;
                    acc += pixel * flt.data[ky * KSIZE + kx];
                }
            }
            arr.data[y * W + x] = acc;
        }
    }
    return arr;
}

constexpr IntArray<H * W> IMG_IN = make_img();
constexpr IntArray<H * W> GOLDEN = make_golden(IMG_IN, FILTER_W);

__global__ void conv2d_kernel(const int* img, const int* filter, int* out, int h, int w) {
    __shared__ int s_tile[STILE_Y][STILE_X];

    int tx = (int)threadIdx.x;
    int ty = (int)threadIdx.y;
    int tid = ty * TILE_X + tx;

    for (int tile_y = 0; tile_y < h; tile_y += TILE_Y) {
        for (int tile_x = 0; tile_x < w; tile_x += TILE_X) {
            // Cooperatively load (TILE_Y + 2) x (TILE_X + 2) tile with zero-padded halo
            for (int idx = tid; idx < STILE_Y * STILE_X; idx += TILE_Y * TILE_X) {
                int sy = idx / STILE_X;
                int sx = idx % STILE_X;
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

int img_out[H * W];

int main() {
    printf(">>>>>>> conv2d_test >>>>>>>\n");

    yavg::launch(dim3(TILE_X, TILE_Y), conv2d_kernel, IMG_IN.data, FILTER_W.data, img_out, H, W);

    for (int i = 0; i < H * W; i++) {
        if (img_out[i] != GOLDEN.data[i]) {
            printf("conv2d_test FAILED at (%d, %d): %d != %d\n",
                   i / W, i % W, img_out[i], GOLDEN.data[i]);
            return 1;
        }
    }

    printf("conv2d_test PASSED\n");
    return 0;
}
