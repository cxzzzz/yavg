#include "yavg.h"
#include "yavg_print.h"

constexpr int ROWS = 64;
constexpr int COLS = 64;
constexpr int MAX_NNZ = 512;

struct CsrMatrix {
    int row_ptr[ROWS + 1];
    int col_idx[MAX_NNZ];
    int vals[MAX_NNZ];
    int nnz;
};

template <int Size>
struct IntArray {
    int data[Size];
};

constexpr IntArray<COLS> make_x() {
    IntArray<COLS> arr{};
    for (int c = 0; c < COLS; c++) {
        arr.data[c] = ((c * 5 + 3) % 23) - 11;
    }
    return arr;
}

constexpr CsrMatrix make_csr() {
    CsrMatrix m{};
    int nnz = 0;
    unsigned int seed = 0x13579BDFu;
    for (int r = 0; r < ROWS; r++) {
        m.row_ptr[r] = nnz;
        int row_len = 1 + ((r * 3 + (r & 3) * 2) % 10);
        for (int j = 0; j < row_len; j++) {
            seed = seed * 1664525u + 1013904223u;
            m.col_idx[nnz] = (int)((seed >> 16) % COLS);
            m.vals[nnz] = (int)(((seed >> 8) % 19) - 9);
            nnz++;
        }
    }
    m.row_ptr[ROWS] = nnz;
    m.nnz = nnz;
    return m;
}

constexpr IntArray<ROWS> make_golden(const CsrMatrix& m, const IntArray<COLS>& x) {
    IntArray<ROWS> arr{};
    for (int r = 0; r < ROWS; r++) {
        int acc = 0;
        for (int k = m.row_ptr[r]; k < m.row_ptr[r + 1]; k++) {
            acc += m.vals[k] * x.data[m.col_idx[k]];
        }
        arr.data[r] = acc;
    }
    return arr;
}

constexpr CsrMatrix CSR = make_csr();
constexpr IntArray<COLS> VEC_X = make_x();
constexpr IntArray<ROWS> GOLDEN = make_golden(CSR, VEC_X);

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

int vec_y[ROWS];

int main() {
    printf(">>>>>>> spmv_test >>>>>>>\n");

    yavg::launch(dim3(THREAD_NUM), spmv_csr_kernel,
                 CSR.row_ptr, CSR.col_idx, CSR.vals, VEC_X.data, vec_y, ROWS);

    for (int r = 0; r < ROWS; r++) {
        if (vec_y[r] != GOLDEN.data[r]) {
            printf("spmv_test FAILED at row %d: %d != %d\n", r, vec_y[r], GOLDEN.data[r]);
            return 1;
        }
    }

    printf("spmv_test PASSED (rows=%d, nnz=%d)\n", ROWS, CSR.nnz);
    return 0;
}
