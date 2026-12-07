#include "yavg.h"
#include "yavg_print.h"

/* 1. 验证 .init_array 全局 C++ 动态构造函数 */
struct GlobalInitTable {
    static constexpr int SIZE = 16;
    int values[SIZE];
    int checksum;

    GlobalInitTable(int scale, int bias) : checksum(0) {
        for (int i = 0; i < SIZE; i++) {
            values[i] = i * scale + bias;
            checksum += values[i];
        }
    }
};

GlobalInitTable g_table(3, 7);

/* 2. 验证带 __device__ 成员函数和操作符重载的 C++ 结构体 */
struct Vec2 {
    int x;
    int y;

    __device__ constexpr Vec2(int x_ = 0, int y_ = 0) : x(x_), y(y_) {}

    __device__ Vec2 operator+(const Vec2& rhs) const {
        return Vec2(x + rhs.x, y + rhs.y);
    }

    __device__ int dot(const Vec2& rhs) const {
        return x * rhs.x + y * rhs.y;
    }
};

/* 3. 验证局部 RAII 构造/析构（每线程独立栈上对象） */
struct ScopedAdder {
    int* target;
    int delta;

    __device__ ScopedAdder(int* t, int d) : target(t), delta(d) {}
    __device__ ~ScopedAdder() { *target += delta; }
};

/* 4. 验证模板核函数 + 类方法 + 分支发散 */
template <typename T>
__global__ void saxpy_kernel(const T* x, const T* y, T* out, T a, int n) {
    for (int i = (int)threadIdx.x; i < n; i += (int)blockDim.x) {
        Vec2 u(x[i], y[i]);
        Vec2 v(a, 1);
        T val = (T)u.dot(v);
        if ((i & 1) == 0) {
            ScopedAdder guard(&val, 10);
        }
        out[i] = val;
    }
}

/* 5. 验证 2D block + __shared__ + 第二次不同 blockDim launch */
__global__ void grid_accumulate_kernel(const int* base, int* grid_out, int bonus) {
    __shared__ int scratch[16];
    unsigned int idx = threadIdx.y * blockDim.x + threadIdx.x;
    scratch[idx] = base[idx] + (int)(threadIdx.x * 10 + threadIdx.y);
    __syncthreads();

    int neighbor = scratch[(idx + 1) % blockDim.count()];
    grid_out[idx] = scratch[idx] + neighbor + bonus;
}

static_assert(dim3(3, 3).count() == 9, "dim3::count() must be constexpr");
static_assert(dim3(11).count() == 11, "dim3 single-arg constructor must default y/z to 1");

int buf_x[16];
int buf_y[16];
int buf_saxpy[16];
int buf_grid[9];

int main() {
    printf(">>>>>>> cpp_features_test >>>>>>>\n");

    /* 校验全局构造函数 (.init_array) */
    int expected_checksum = 0;
    for (int i = 0; i < GlobalInitTable::SIZE; i++) {
        int exp = i * 3 + 7;
        if (g_table.values[i] != exp) {
            printf("FAILED global ctor at %d: %d != %d\n", i, g_table.values[i], exp);
            return 1;
        }
        expected_checksum += exp;
    }
    if (g_table.checksum != expected_checksum) {
        printf("FAILED global ctor checksum: %d != %d\n", g_table.checksum, expected_checksum);
        return 1;
    }

    for (int i = 0; i < 16; i++) {
        buf_x[i] = g_table.values[i];
        buf_y[i] = i * 2;
    }

    /* Launch 1: 1D 11 线程 + 模板核函数 + 类方法 + 局部 RAII */
    yavg::launch(dim3(11), saxpy_kernel<int>, buf_x, buf_y, buf_saxpy, 2, 16);

    for (int i = 0; i < 16; i++) {
        int exp = buf_x[i] * 2 + buf_y[i] + ((i & 1) == 0 ? 10 : 0);
        if (buf_saxpy[i] != exp) {
            printf("FAILED launch 1 saxpy at %d: %d != %d\n", i, buf_saxpy[i], exp);
            return 1;
        }
    }

    /* Launch 2: 2D 3x3 (9 线程) + 共享内存 + 复用前一次 launch 的输出 */
    dim3 block2d(3, 3);
    yavg::launch(block2d, grid_accumulate_kernel, buf_saxpy, buf_grid, 5);

    int scratch_golden[9];
    for (int y = 0; y < 3; y++) {
        for (int x = 0; x < 3; x++) {
            int idx = y * 3 + x;
            scratch_golden[idx] = buf_saxpy[idx] + x * 10 + y;
        }
    }
    for (int idx = 0; idx < 9; idx++) {
        int exp = scratch_golden[idx] + scratch_golden[(idx + 1) % 9] + 5;
        if (buf_grid[idx] != exp) {
            printf("FAILED launch 2 grid at %d: %d != %d\n", idx, buf_grid[idx], exp);
            return 1;
        }
    }

    /* Launch 3: 1D 单 warp (3 线程) + 栈上局部变量传参 */
    int small_out[3] = {0, 0, 0};
    yavg::launch(dim3(3), saxpy_kernel<int>, buf_grid, buf_y, small_out, 3, 3);

    for (int i = 0; i < 3; i++) {
        int exp = buf_grid[i] * 3 + buf_y[i] + ((i & 1) == 0 ? 10 : 0);
        if (small_out[i] != exp) {
            printf("FAILED launch 3 small at %d: %d != %d\n", i, small_out[i], exp);
            return 1;
        }
    }

    printf("cpp_features_test PASSED\n");
    return 0;
}
