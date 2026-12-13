#include "yavg.h"
#include "yavg_print.h"

constexpr int ROWS = 64;
constexpr int COLS = 64;
constexpr int MAX_NNZ = 512;

__global__ void spmv_csr_kernel(const int* row_ptr, const int* col_idx, const int* vals,
                                const int* x, int* y, int num_rows) {
    for (int row = (int)threadIdx.x; row < num_rows; row += (int)blockDim.x) {
        int start = row_ptr[row];
        int end = row_ptr[row + 1];
        int sum = 0;
        for (int k = start; k < end; k++) {
            sum += vals[k] * x[col_idx[k]];
        }
        y[row] = sum;
    }
}

int row_ptr[ROWS + 1];
int col_idx[MAX_NNZ];
int vals[MAX_NNZ];
int vec_x[COLS];
int vec_y[ROWS];

int main() {
    printf(">>>>>>> spmv_test >>>>>>>\n");

    for (int c = 0; c < COLS; c++) {
        vec_x[c] = ((c * 5 + 3) % 23) - 11;
    }

    // Build a deterministic irregular CSR matrix with varying row lengths (1..10)
    int nnz = 0;
    unsigned int seed = 0x13579BDFu;
    for (int r = 0; r < ROWS; r++) {
        row_ptr[r] = nnz;
        int row_len = 1 + ((r * 3 + (r & 3) * 2) % 10);
        for (int j = 0; j < row_len; j++) {
            seed = seed * 1664525u + 1013904223u;
            col_idx[nnz] = (int)((seed >> 16) % COLS);
            vals[nnz] = (int)(((seed >> 8) % 19) - 9);
            nnz++;
        }
        vec_y[r] = 0;
    }
    row_ptr[ROWS] = nnz;

    yavg::launch(dim3(THREAD_NUM), spmv_csr_kernel, row_ptr, col_idx, vals, vec_x, vec_y, ROWS);

    for (int r = 0; r < ROWS; r++) {
        int expected = 0;
        for (int k = row_ptr[r]; k < row_ptr[r + 1]; k++) {
            expected += vals[k] * vec_x[col_idx[k]];
        }
        if (vec_y[r] != expected) {
            printf("spmv_test FAILED at row %d: %d != %d\n", r, vec_y[r], expected);
            return 1;
        }
    }

    printf("spmv_test PASSED (rows=%d, nnz=%d)\n", ROWS, nnz);
    return 0;
}
