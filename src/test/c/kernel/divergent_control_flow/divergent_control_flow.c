#include "yavg.h"
#include "yavg_print.h"

#define NUM_THREADS 11

int out_multi_exit[NUM_THREADS];
int out_loop_if[NUM_THREADS];
int out_if_loop[NUM_THREADS];
int out_break_cont[NUM_THREADS];
int out_nested_loop[NUM_THREADS];

/* 1. Multi-batch divergent loop: every thread in a warp exits on a different
 *    iteration, and ALL threads must remain active after the loop to write results. */
__device__ int test_multi_exit_loop(int tid) {
    int trips = (tid % 4) + 1;
    int acc = 0;
    for (int i = 0; i < trips; i++) {
        acc += (i + 1) * 10;
    }
    /* Post-loop work executed by ALL threads (not just tid == 0) */
    return acc + tid + 1000;
}

/* 2. Divergent loop containing a divergent if-else inside the body. */
__device__ int test_loop_with_if_else(int tid) {
    int trips = (tid % 4) + 2;
    int acc = 0;
    for (int i = 0; i < trips; i++) {
        if (((tid + i) & 1) == 0) {
            acc += (i + 1);
        } else {
            acc += (i + 1) * 3;
        }
    }
    return acc + 100;
}

/* 3. Divergent if-else where BOTH branches contain divergent loops. */
__device__ int test_if_else_with_loops(int tid) {
    int acc = 0;
    if ((tid & 1) == 0) {
        int trips = (tid % 4) + 1;
        for (int i = 0; i < trips; i++) {
            acc += 7;
        }
    } else {
        int trips = (tid % 3) + 2;
        for (int i = 0; i < trips; i++) {
            acc += 11;
        }
    }
    return acc + tid;
}

/* 4. Divergent loop with both continue and early break. */
__device__ int test_break_and_continue(int tid) {
    int stop = (tid % 4) + 2;
    int skip = tid % 3;
    int acc = 0;
    for (int i = 0; i < 8; i++) {
        if (i == skip) {
            continue;
        }
        if (i == stop) {
            break;
        }
        acc += (i + 1);
    }
    return acc + 500;
}

/* 5. Nested two-level divergent loops. */
__device__ int test_nested_divergent_loops(int tid) {
    int outer_trips = (tid % 4) + 1;
    int acc = 0;
    for (int o = 0; o < outer_trips; o++) {
        int inner_trips = ((tid + o) % 3) + 1;
        for (int in = 0; in < inner_trips; in++) {
            acc += (o + 1) * (in + 1);
        }
    }
    return acc + 2000;
}

__global__ void divergent_control_flow_test() {
    int tid = threadIdx.x;

    out_multi_exit[tid] = test_multi_exit_loop(tid);
    out_loop_if[tid] = test_loop_with_if_else(tid);
    out_if_loop[tid] = test_if_else_with_loops(tid);
    out_break_cont[tid] = test_break_and_continue(tid);
    out_nested_loop[tid] = test_nested_divergent_loops(tid);

    __syncthreads();

    if (tid == 0) {
        printf(">>>>>>> divergent_control_flow_test >>>>>>>\n");
        int failed = 0;
        for (int t = 0; t < NUM_THREADS; t++) {
            /* Golden 1 */
            int trips1 = (t % 4) + 1;
            int g1 = 0;
            for (int i = 0; i < trips1; i++) g1 += (i + 1) * 10;
            g1 += t + 1000;

            /* Golden 2 */
            int trips2 = (t % 4) + 2;
            int g2 = 0;
            for (int i = 0; i < trips2; i++) {
                if (((t + i) & 1) == 0) g2 += (i + 1);
                else g2 += (i + 1) * 3;
            }
            g2 += 100;

            /* Golden 3 */
            int g3 = 0;
            if ((t & 1) == 0) {
                int tr = (t % 4) + 1;
                for (int i = 0; i < tr; i++) g3 += 7;
            } else {
                int tr = (t % 3) + 2;
                for (int i = 0; i < tr; i++) g3 += 11;
            }
            g3 += t;

            /* Golden 4 */
            int stop = (t % 4) + 2;
            int skip = t % 3;
            int g4 = 0;
            for (int i = 0; i < 8; i++) {
                if (i == skip) continue;
                if (i == stop) break;
                g4 += (i + 1);
            }
            g4 += 500;

            /* Golden 5 */
            int ot = (t % 4) + 1;
            int g5 = 0;
            for (int o = 0; o < ot; o++) {
                int it = ((t + o) % 3) + 1;
                for (int in = 0; in < it; in++) g5 += (o + 1) * (in + 1);
            }
            g5 += 2000;

            if (out_multi_exit[t] != g1) {
                printf("FAILED multi_exit t=%d: %d != %d\n", t, out_multi_exit[t], g1);
                failed = 1;
            }
            if (out_loop_if[t] != g2) {
                printf("FAILED loop_if t=%d: %d != %d\n", t, out_loop_if[t], g2);
                failed = 1;
            }
            if (out_if_loop[t] != g3) {
                printf("FAILED if_loop t=%d: %d != %d\n", t, out_if_loop[t], g3);
                failed = 1;
            }
            if (out_break_cont[t] != g4) {
                printf("FAILED break_cont t=%d: %d != %d\n", t, out_break_cont[t], g4);
                failed = 1;
            }
            if (out_nested_loop[t] != g5) {
                printf("FAILED nested_loop t=%d: %d != %d\n", t, out_nested_loop[t], g5);
                failed = 1;
            }
        }
        if (failed == 0) {
            printf("divergent_control_flow_test PASSED\n");
        }
    }
}

LAUNCH_KERNEL(divergent_control_flow_test, ((dim3){NUM_THREADS, 1, 1}))
