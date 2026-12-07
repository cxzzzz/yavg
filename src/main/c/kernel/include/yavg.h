#pragma once

#include "yavg_arch.h"

#define YAVG_STR_HELPER(x) #x
#define YAVG_TO_STR(x) YAVG_STR_HELPER(x)

#define __shared__ __attribute__((section(".shared"))) static
#define __local__ __thread __attribute__((section(".local")))
#define __global__ __attribute__((section(".text.kernel")))
#define __device__ inline __attribute__((always_inline))

struct dim3 {
    unsigned int x, y, z;

    constexpr dim3(unsigned int x_ = 1, unsigned int y_ = 1, unsigned int z_ = 1)
        : x(x_), y(y_), z(z_) {}

    constexpr unsigned int count() const { return x * y * z; }
};

extern __local__ dim3 threadIdx;

/* Symbols referenced directly by start.S */
extern "C" {
int main();
extern dim3 blockDim;
void yavg_init();
void yavg_launch_raw(unsigned int bx, unsigned int by, unsigned int bz,
                     void (*fn)(void*), void* args);
}

__device__ int yavg_thread_id_in_warp() {
    int result;
    asm volatile(
        "csrr %[out], " YAVG_TO_STR(CSR_THREADID_IN_WARP)
        : [out] "=r"(result)
    );
    return result;
}

__device__ int yavg_thread_id() {
    int result;
    asm volatile(
        "csrr %[out], " YAVG_TO_STR(CSR_THREADID)
        : [out] "=r"(result)
    );
    return result;
}

__device__ int yavg_warp_id() {
    int result;
    asm volatile(
        "csrr %[out], " YAVG_TO_STR(CSR_WARPID)
        : [out] "=r"(result)
    );
    return result;
}

__device__ void yavg_barrier(int barrier_id, int warp_num) {
    asm volatile(
        ".insn r " YAVG_TO_STR(OPC_CUSTOM0) ", " YAVG_TO_STR(F3_BAR) ", " YAVG_TO_STR(F7_BAR)
        ", x0, %[barrier_id], %[warp_num]"
        :
        : [barrier_id] "r"(barrier_id), [warp_num] "r"(warp_num)
        : "memory"
    );
}

__device__ void __syncthreads() {
    asm volatile("fence iorw, iorw" ::: "memory");
    int activeWarpNum = (int)((blockDim.count() + THREAD_NUM_PER_WARP - 1)
                              >> LOG2_THREAD_NUM_PER_WARP);
    yavg_barrier(0, activeWarpNum);
}

namespace yavg {

namespace detail {

template <unsigned int... Is>
struct IndexSeq {};

template <unsigned int N, unsigned int... Is>
struct MakeIndexSeq : MakeIndexSeq<N - 1, N - 1, Is...> {};

template <unsigned int... Is>
struct MakeIndexSeq<0, Is...> {
    using type = IndexSeq<Is...>;
};

template <unsigned int I, typename T>
struct ArgLeaf {
    T value;
};

template <typename Seq, typename... Ts>
struct ArgPack;

template <unsigned int... Is, typename... Ts>
struct ArgPack<IndexSeq<Is...>, Ts...> : ArgLeaf<Is, Ts>... {
    constexpr ArgPack(Ts... vs) : ArgLeaf<Is, Ts>{vs}... {}
};

template <unsigned int I, typename T>
__device__ T& get_arg(ArgLeaf<I, T>& leaf) {
    return leaf.value;
}

template <typename Seq, typename Fn, typename... Args>
struct LaunchContextImpl;

template <unsigned int... Is, typename Fn, typename... Args>
struct LaunchContextImpl<IndexSeq<Is...>, Fn, Args...> {
    Fn fn;
    ArgPack<IndexSeq<Is...>, Args...> args;

    static void trampoline(void* raw) {
        auto* ctx = static_cast<LaunchContextImpl*>(raw);
        ctx->fn(get_arg<Is>(ctx->args)...);
    }
};

template <typename Fn, typename... Args>
using LaunchContext = LaunchContextImpl<typename MakeIndexSeq<sizeof...(Args)>::type, Fn, Args...>;

} // namespace detail

template <typename Fn, typename... Args>
inline void launch(dim3 block, Fn fn, Args... args) {
    detail::LaunchContext<Fn, Args...> ctx{fn, {args...}};
    yavg_launch_raw(block.x, block.y, block.z,
                    &detail::LaunchContext<Fn, Args...>::trampoline, &ctx);
}

} // namespace yavg
