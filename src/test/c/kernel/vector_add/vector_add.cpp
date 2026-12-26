#include "yavg.h"
#include "yavg_print.h"

__global__ void vector_add(const int* A, const int* B, int* C, int n) {
    for (int i = threadIdx.x; i < n; i += blockDim.x) {
        C[i] = A[i] + B[i];
    }
}

constexpr int N = 200;
int A[N], B[N], C[N], Golden[N];

int main() {
    printf(">>>>>>> vector_add_test >>>>>>>\n");
    for (int i = 0; i < N; i++) {
        A[i] = i;
        B[i] = i;
        Golden[i] = i + i;
    }

    yavg::launch(dim3(THREAD_NUM), vector_add, A, B, C, N);

    for (int i = 0; i < N; i++) {
        if (C[i] != Golden[i]) {
            printf("vector_add_test FAILED at index %d: %d != %d\n", i, C[i], Golden[i]);
            return 1;
        }
    }
    printf("vector_add_test PASSED\n");
    return 0;
}
