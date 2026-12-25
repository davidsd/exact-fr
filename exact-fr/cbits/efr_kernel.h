/* efr_kernel.h: the exact kernel of exact-fr.
   Stateless: bytes in, bytes out.

   Matrix buffer: int64 rows, int64 cols, then rows*cols entries in row-major order. An entry (a rational in lowest terms,
   denominator > 0) is: int64 nnum (minus the byte count of the numerator's magnitude if the numerator is negative; 0 for
   zero), |numerator| as nnum big-endian bytes, int64 nden (> 0), the denominator as nden big-endian bytes. All int64
   little-endian.
   Sparse matrix buffer: int64 rows, int64 cols, int64 nnz, then nnz triples (int64 i, int64 j, entry), (i, j) strictly
   increasing in row-major order, no explicit zeros.
   A list of sparse matrices: int64 count, then for each an int64 byte length and the buffer. */
#ifndef EFR_KERNEL_H
#define EFR_KERNEL_H
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define EFR_OK 0
#define EFR_BAD_INPUT 1
#define EFR_SINGULAR 2
#define EFR_TOO_LARGE 3

#define EFR_PD 0
#define EFR_PSD 1
#define EFR_NEG_PIVOT 2
#define EFR_ZERO_DIAG_NONZERO_ROW 3
#define EFR_UNDECIDED 4

typedef struct { uint8_t *data; int64_t len; } efr_buf;

void efr_buf_free(efr_buf *b);
int efr_init(void);

int efr_rref(const uint8_t *A, int64_t alen, efr_buf *R, efr_buf *pivot_cols, char *err, int64_t errlen);
int efr_nullspace(const uint8_t *A, int64_t alen, efr_buf *N, char *err, int64_t errlen);
int efr_solve(const uint8_t *A, int64_t alen, const uint8_t *B, int64_t blen, efr_buf *X, char *err, int64_t errlen);
int efr_ldlt_psd(const uint8_t *A, int64_t alen, int32_t *verdict, int64_t *where_i, int64_t *where_j,
                 efr_buf *pivot_rows, efr_buf *K, char *err, int64_t errlen);
/* Positive definiteness of a symmetric rational matrix by LDL^T in ball arithmetic at prec bits: verdict EFR_PD
   (proved positive definite), EFR_NEG_PIVOT (proved not; where_i = the pivot), or EFR_UNDECIDED (where_i = the pivot
   whose ball contains 0: try more bits, or efr_ldlt_psd). */
int efr_pd_balls(const uint8_t *A, int64_t alen, int64_t prec, int32_t *verdict, int64_t *where_i, char *err, int64_t errlen);
/* W: sparse n x k; S: `count` sparse symmetric n x n matrices given by their upper triangle (i <= j); out: the list of the
   `count` sparse k x k matrices W^T S W, upper triangle (a <= c). */
int efr_congruences(const uint8_t *W, int64_t wlen, int64_t count, const uint8_t *S, int64_t slen, efr_buf *out,
                    char *err, int64_t errlen);
/* Sparse dense-free elimination modulo the prime p (< 2^63): rank and the pivot columns (caller's array of cols
   entries, the first `rank` are set, increasing). v[t] < p. Entries (i[t], j[t]) need not be sorted; repeats add. */
int efr_rank_mod_p(uint64_t p, int64_t rows, int64_t cols, int64_t nnz, const int64_t *i, const int64_t *j,
                   const uint64_t *v, int64_t *rank, int64_t *pivot_cols, char *err, int64_t errlen);
/* The same, and the rows that raised the rank (in the order they did: rows are taken in increasing index; the caller's
   array has min(rows, cols) entries, the first `rank` are set). A row is independent of the rows before it.
   units_first: the rows with a single nonzero are taken before all others; the same pivot columns, less work. */
int efr_rank_mod_p_rows(uint64_t p, int64_t rows, int64_t cols, int64_t nnz, const int64_t *i, const int64_t *j,
                        const uint64_t *v, int64_t *rank, int64_t *pivot_cols, int64_t *pivot_rows, int64_t units_first, char *err,
                        int64_t errlen);
/* Floating point, proposals only (cbits/efr_float.cpp, plain double, no FLINT): eigenvalues (ascending) and
   eigenvectors (columns, row-major n x n) of a symmetric n x n matrix by cyclic Jacobi; and the singular values
   (descending) and right singular vectors (rows of Vt, row-major u x u) of an r x u matrix by one-sided Jacobi. */
int efr_sym_eigen_d(int64_t n, const double *a, double *values, double *vectors);
int efr_svd_right_d(int64_t r, int64_t u, const double *a, double *sing, double *vt);
/* The dense product A B; the columns of A must be as many as the rows of B. */
int efr_mul(const uint8_t *A, int64_t alen, const uint8_t *B, int64_t blen, efr_buf *C, char *err, int64_t errlen);

#ifdef __cplusplus
}
#endif
#endif
