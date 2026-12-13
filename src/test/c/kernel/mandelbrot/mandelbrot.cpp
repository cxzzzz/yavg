#include "yavg.h"
#include "yavg_print.h"

constexpr int W = 16;
constexpr int H = 16;
constexpr int MAX_ITER = 32;

// Q11 fixed-point format: 1.0 == 2048. Max intermediate square < 4.2e8 < 2^31.
constexpr int SHIFT = 11;
constexpr int ESCAPE_LIMIT = 4 << SHIFT;
constexpr int X_MIN = -(2 << SHIFT);       // -2.0
constexpr int X_MAX = (1 << SHIFT);        // +1.0
constexpr int Y_MIN = -(6 << (SHIFT - 2)); // -1.5
constexpr int Y_MAX = (6 << (SHIFT - 2));  // +1.5

struct MandelbrotGolden {
    int iters[H * W];
    int total_iters;
};

constexpr __device__ int mandelbrot_pixel(int cx, int cy, int max_iter) {
    int x = 0;
    int y = 0;
    int iter = 0;
    while (iter < max_iter) {
        int xx = (x * x) >> SHIFT;
        int yy = (y * y) >> SHIFT;
        if (xx + yy > ESCAPE_LIMIT) {
            break;
        }
        int next_y = ((x * y) >> (SHIFT - 1)) + cy;
        int next_x = xx - yy + cx;
        x = next_x;
        y = next_y;
        iter++;
    }
    return iter;
}

constexpr MandelbrotGolden make_golden() {
    MandelbrotGolden g{};
    int dx = (X_MAX - X_MIN) / W;
    int dy = (Y_MAX - Y_MIN) / H;
    int sum = 0;
    for (int py = 0; py < H; py++) {
        int cy = Y_MIN + py * dy;
        for (int px = 0; px < W; px++) {
            int cx = X_MIN + px * dx;
            int it = mandelbrot_pixel(cx, cy, MAX_ITER);
            g.iters[py * W + px] = it;
            sum += it;
        }
    }
    g.total_iters = sum;
    return g;
}

constexpr MandelbrotGolden GOLDEN = make_golden();

__global__ void mandelbrot_kernel(int* out, int w, int h, int max_iter) {
    int dx = (X_MAX - X_MIN) / w;
    int dy = (Y_MAX - Y_MIN) / h;

    for (int py = (int)threadIdx.y; py < h; py += (int)blockDim.y) {
        int cy = Y_MIN + py * dy;
        for (int px = (int)threadIdx.x; px < w; px += (int)blockDim.x) {
            int cx = X_MIN + px * dx;
            out[py * w + px] = mandelbrot_pixel(cx, cy, max_iter);
        }
    }
}

int out_iters[H * W];

int main() {
    printf(">>>>>>> mandelbrot_test >>>>>>>\n");

    yavg::launch(dim3(4, WARP_NUM), mandelbrot_kernel, out_iters, W, H, MAX_ITER);

    for (int i = 0; i < H * W; i++) {
        if (out_iters[i] != GOLDEN.iters[i]) {
            printf("mandelbrot_test FAILED at (%d, %d): %d != %d\n",
                   i % W, i / W, out_iters[i], GOLDEN.iters[i]);
            return 1;
        }
    }

    printf("mandelbrot_test PASSED (total_iters=%d)\n", GOLDEN.total_iters);
    return 0;
}
