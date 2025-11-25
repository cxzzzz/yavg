#include "yavg.h"
#include "yavg_print.h"

__device__ void vector_add(const int *A, const int *B, int *C, int n) {
    for (int i = threadIdx.x; i < n; i += blockDim.x) {
        C[i] = A[i] + B[i];
    }
}

#define N 200
int A[N], B[N], C[N], Golden[N];
__global__ void vector_add_test(){
    if(threadIdx.x == 0){
        printf(">>>>>>> vector_add_test >>>>>>>\n");
        for (int i = 0; i < N; i++) {
            A[i] = i;
            B[i] = i;
            Golden[i] = i + i;
        }
    }
    __syncthreads();
    vector_add(A, B, C, N);
    __syncthreads();
    if(threadIdx.x == 0){
        for(int i = 0; i < N; i++){
            if(C[i] != Golden[i]){
                printf("vector_add_test FAILED at index %d: %d != %d\n",i,C[i],Golden[i]);
                return;
            }
        }
        printf("vector_add_test PASSED\n");
    }
}
LAUNCH_KERNEL(vector_add_test, ((dim3){11,1,1}))
