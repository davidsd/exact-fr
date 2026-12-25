// efr_kernel.cpp: the exact kernel of exact-fr: FLINT 3.5 and GMP behind a C ABI; see efr_kernel.h for the encodings.
//
// Rules: no state between calls (every call decodes its inputs, computes, encodes its outputs, frees what it
// allocated and calls flint_cleanup()); arguments are validated so that FLINT has no reason to fail; a failure inside
// FLINT/GMP or of a C++ container (out of memory, say) ends the process with a message and _Exit(70), because FLINT cannot
// return after one and its state is then unusable (efr_init installs the handlers); every call is single-threaded and
// deterministic; no exception crosses the boundary (our own BadInput is thrown and caught inside our frames only, never
// through FLINT's; any other one ends the process, see efr_guard.h).
#include "efr_guard.h"
#include "efr_kernel.h"

#include <gmp.h>  // before FLINT, so that its mpz conversions are declared
#include <flint/flint.h>
#include <flint/fmpz.h>
#include <flint/fmpq.h>
#include <flint/fmpz_mat.h>
#include <flint/fmpq_mat.h>
#include <flint/nmod.h>
#include <flint/nmod_vec.h>
#include <flint/ulong_extras.h>
#include <flint/arb.h>
#include <flint/arb_mat.h>

#include <algorithm>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

namespace {

thread_local const char *g_call = "(none)";  // the running function, for messages

struct BadInput { std::string msg; int code; };
[[noreturn]] void bad(const std::string &m, int code = EFR_BAD_INPUT) { throw BadInput{m, code}; }

void fatal_abort() { end_process(g_call, "FLINT aborted"); }
void fatal_throw(flint_err_t, const char *fmt, va_list ap) {
  char message[1000];
  std::vsnprintf(message, sizeof message, fmt, ap);
  end_process(g_call, message);
}

// ---------------------------------------------------------------- RAII wrappers
struct Z { fmpz_t v; Z() { fmpz_init(v); } ~Z() { fmpz_clear(v); } Z(const Z &) = delete; Z &operator=(const Z &) = delete; };
struct Q { fmpq_t v; Q() { fmpq_init(v); } ~Q() { fmpq_clear(v); } Q(const Q &) = delete; Q &operator=(const Q &) = delete; };
struct QMat {
  fmpq_mat_t m;
  QMat(slong r, slong c) { fmpq_mat_init(m, r, c); }
  ~QMat() { fmpq_mat_clear(m); }
  QMat(const QMat &) = delete; QMat &operator=(const QMat &) = delete;
};
struct ZMat {
  fmpz_mat_t m;
  ZMat(slong r, slong c) { fmpz_mat_init(m, r, c); }
  ~ZMat() { fmpz_mat_clear(m); }
  ZMat(const ZMat &) = delete; ZMat &operator=(const ZMat &) = delete;
};
struct Mpz { mpz_t v; Mpz() { mpz_init(v); } ~Mpz() { mpz_clear(v); } };

// ---------------------------------------------------------------- decoding
struct Reader {
  const uint8_t *p; int64_t len, pos = 0;
  Reader(const uint8_t *d, int64_t l) : p(d), len(l) {}
  int64_t i64() {
    if (pos + 8 > len) bad("buffer ends inside an int64 at byte " + std::to_string(pos));
    int64_t x; std::memcpy(&x, p + pos, 8); pos += 8; return x;
  }
  const uint8_t *take(int64_t n) {
    if (n < 0 || pos + n > len) bad("buffer ends inside an integer at byte " + std::to_string(pos));
    const uint8_t *r = p + pos; pos += n; return r;
  }
  void done() const { if (pos != len) bad("trailing bytes after the data (" + std::to_string(len - pos) + ")"); }
};

void read_mag(Reader &r, int64_t nbytes, fmpz_t out) {
  const uint8_t *b = r.take(nbytes);
  if (nbytes == 0) { fmpz_zero(out); return; }
  if (b[0] == 0) bad("integer with a leading zero byte");
  Mpz t;
  mpz_import(t.v, (size_t)nbytes, 1, 1, 1, 0, b);
  fmpz_set_mpz(out, t.v);
}

void read_rat(Reader &r, fmpq_t q) {
  int64_t nn = r.i64();
  bool neg = nn < 0;
  if (neg) nn = -nn;
  read_mag(r, nn, fmpq_numref(q));
  if (neg) fmpz_neg(fmpq_numref(q), fmpq_numref(q));
  int64_t nd = r.i64();
  if (nd <= 0) bad("denominator with no bytes");
  read_mag(r, nd, fmpq_denref(q));
  if (fmpz_sgn(fmpq_denref(q)) <= 0) bad("denominator not positive");
  if (!fmpq_is_canonical(q)) bad("rational not in lowest terms");
}

void check_shape(int64_t rows, int64_t cols) {
  if (rows < 0 || cols < 0) bad("negative matrix dimension");
  if (rows > (int64_t)1 << 31 || cols > (int64_t)1 << 31) bad("matrix dimension too large", EFR_TOO_LARGE);
}

// Dense matrix buffer -> fmpq_mat (initialized here; caller owns).
std::unique_ptr<QMat> read_dense(Reader &r) {
  int64_t rows = r.i64(), cols = r.i64();
  check_shape(rows, cols);
  if (rows * cols * 16 > r.len) bad("matrix buffer shorter than its shape");
  // owned from here on: read_rat throws at a malformed entry
  auto out = std::make_unique<QMat>(rows, cols);
  for (int64_t i = 0; i < rows; i++)
    for (int64_t j = 0; j < cols; j++) read_rat(r, fmpq_mat_entry(out->m, i, j));
  return out;
}

struct SEntry { int64_t i, j; fmpq v; };
struct Sparse {
  int64_t rows = 0, cols = 0;
  std::vector<SEntry> e;
  ~Sparse() { for (auto &x : e) fmpq_clear(&x.v); }
};

void read_sparse(Reader &r, Sparse &s, bool upper) {
  s.rows = r.i64(); s.cols = r.i64();
  check_shape(s.rows, s.cols);
  int64_t nnz = r.i64();
  if (nnz < 0 || nnz * 32 > r.len) bad("sparse buffer shorter than its entry count");
  s.e.reserve(nnz);
  int64_t pi = -1, pj = -1;
  for (int64_t t = 0; t < nnz; t++) {
    SEntry x; x.i = r.i64(); x.j = r.i64();
    fmpq_init(&x.v);
    s.e.push_back(x);
    read_rat(r, &s.e.back().v);
    if (x.i < 0 || x.i >= s.rows || x.j < 0 || x.j >= s.cols) bad("sparse entry index out of range");
    if (upper && x.i > x.j) bad("symmetric sparse entry below the diagonal");
    if (x.i < pi || (x.i == pi && x.j <= pj)) bad("sparse entries not strictly increasing");
    if (fmpq_is_zero(&s.e.back().v)) bad("explicit zero in a sparse matrix");
    pi = x.i; pj = x.j;
  }
}

// ---------------------------------------------------------------- encoding
struct Writer {
  std::vector<uint8_t> b;
  void i64(int64_t x) { uint8_t t[8]; std::memcpy(t, &x, 8); b.insert(b.end(), t, t + 8); }
  void mag(const fmpz_t z) {  // |z| as big-endian bytes; returns via the count written before
    Mpz t;
    fmpz_get_mpz(t.v, z);
    mpz_abs(t.v, t.v);
    size_t n = mpz_sgn(t.v) == 0 ? 0 : (mpz_sizeinbase(t.v, 2) + 7) / 8;
    size_t at = b.size();
    b.resize(at + n);
    if (n) { size_t cnt = 0; mpz_export(b.data() + at, &cnt, 1, 1, 1, 0, t.v); }
  }
  static int64_t nbytes(const fmpz_t z) { return fmpz_is_zero(z) ? 0 : (int64_t)((fmpz_bits(z) + 7) / 8); }
  void rat(const fmpq_t q) {
    int64_t nn = nbytes(fmpq_numref(q));
    i64(fmpz_sgn(fmpq_numref(q)) < 0 ? -nn : nn);
    mag(fmpq_numref(q));
    i64(nbytes(fmpq_denref(q)));
    mag(fmpq_denref(q));
  }
  void dense(const fmpq_mat_t m) {
    i64(fmpq_mat_nrows(m)); i64(fmpq_mat_ncols(m));
    for (slong i = 0; i < fmpq_mat_nrows(m); i++)
      for (slong j = 0; j < fmpq_mat_ncols(m); j++) rat(fmpq_mat_entry(m, i, j));
  }
  void ints(const std::vector<int64_t> &v) { for (int64_t x : v) i64(x); }
  void out(efr_buf *o) {
    o->len = (int64_t)b.size();
    o->data = (uint8_t *)std::malloc(b.size() ? b.size() : 1);
    if (!o->data) throw std::bad_alloc();
    if (!b.empty()) std::memcpy(o->data, b.data(), b.size());
  }
};

void clear_bufs(std::initializer_list<efr_buf *> bs) {
  for (efr_buf *x : bs) if (x) { std::free(x->data); x->data = nullptr; x->len = 0; }
}
void set_err(char *err, int64_t errlen, const std::string &m) {
  if (!err || errlen <= 0) return;
  std::snprintf(err, (size_t)errlen, "%s: %s", g_call, m.c_str());
}

template <class F>
int guarded(const char *name, char *err, int64_t errlen, std::initializer_list<efr_buf *> outs, F body) {
  g_call = name;
  for (efr_buf *x : outs) if (x) { x->data = nullptr; x->len = 0; }
  int rc = without_exceptions(name, [&]() {
    try {
      return body();
    } catch (const BadInput &e) {
      clear_bufs(outs);
      set_err(err, errlen, e.msg);
      return e.code;
    }
  });
  flint_cleanup();
  g_call = "(none)";
  return rc;
}

// pivot columns of a matrix in reduced row echelon form with the given rank
std::vector<int64_t> pivots_of_rref(const fmpq_mat_t R, slong rank) {
  std::vector<int64_t> piv;
  slong j = 0;
  for (slong i = 0; i < rank; i++) {
    while (fmpq_is_zero(fmpq_mat_entry(R, i, j))) j++;
    piv.push_back(j);
    j++;
  }
  return piv;
}

}  // namespace

// =================================================================================================================
extern "C" {

void efr_buf_free(efr_buf *b) {
  if (!b) return;
  std::free(b->data);
  b->data = nullptr;
  b->len = 0;
}

int efr_init(void) {
  flint_set_abort(fatal_abort);
  flint_set_throw(fatal_throw);
  return EFR_OK;
}

int efr_mul(const uint8_t *A, int64_t alen, const uint8_t *B, int64_t blen, efr_buf *C, char *err, int64_t errlen) {
  return guarded("efr_mul", err, errlen, {C}, [&]() {
    Reader ra(A, alen), rb(B, blen);
    auto a = read_dense(ra);
    ra.done();
    auto b = read_dense(rb);
    rb.done();
    if (fmpq_mat_ncols(a->m) != fmpq_mat_nrows(b->m)) bad("shapes do not match");
    QMat c(fmpq_mat_nrows(a->m), fmpq_mat_ncols(b->m));
    fmpq_mat_mul(c.m, a->m, b->m);
    Writer w; w.dense(c.m); w.out(C);
    return EFR_OK;
  });
}

int efr_rref(const uint8_t *A, int64_t alen, efr_buf *R, efr_buf *pivot_cols, char *err, int64_t errlen) {
  return guarded("efr_rref", err, errlen, {R, pivot_cols}, [&]() {
    Reader ra(A, alen);
    auto a = read_dense(ra);
    ra.done();
    slong r = fmpq_mat_nrows(a->m), c = fmpq_mat_ncols(a->m);
    QMat out(r, c);
    slong rank = (r && c) ? fmpq_mat_rref(out.m, a->m) : 0;
    Writer w; w.dense(out.m); w.out(R);
    Writer wp; wp.ints(pivots_of_rref(out.m, rank)); wp.out(pivot_cols);
    return EFR_OK;
  });
}

int efr_nullspace(const uint8_t *A, int64_t alen, efr_buf *N, char *err, int64_t errlen) {
  return guarded("efr_nullspace", err, errlen, {N}, [&]() {
    Reader ra(A, alen);
    auto a = read_dense(ra);
    ra.done();
    slong r = fmpq_mat_nrows(a->m), c = fmpq_mat_ncols(a->m);
    QMat red(r, c);
    slong rank = (r && c) ? fmpq_mat_rref(red.m, a->m) : 0;
    std::vector<int64_t> piv = pivots_of_rref(red.m, rank);
    std::vector<char> is_piv(c, 0);
    for (int64_t p : piv) is_piv[p] = 1;
    std::vector<slong> fre;
    for (slong j = 0; j < c; j++) if (!is_piv[j]) fre.push_back(j);
    QMat n(c, (slong)fre.size());
    for (size_t f = 0; f < fre.size(); f++) {
      fmpq_one(fmpq_mat_entry(n.m, fre[f], f));
      for (slong i = 0; i < rank; i++) fmpq_neg(fmpq_mat_entry(n.m, piv[i], f), fmpq_mat_entry(red.m, i, fre[f]));
    }
    Writer w; w.dense(n.m); w.out(N);
    return EFR_OK;
  });
}

int efr_solve(const uint8_t *A, int64_t alen, const uint8_t *B, int64_t blen, efr_buf *X, char *err, int64_t errlen) {
  return guarded("efr_solve", err, errlen, {X}, [&]() {
    Reader ra(A, alen), rb(B, blen);
    auto a = read_dense(ra);
    ra.done();
    auto b = read_dense(rb);
    rb.done();
    slong n = fmpq_mat_nrows(a->m);
    if (fmpq_mat_ncols(a->m) != n) bad("A is not square");
    if (fmpq_mat_nrows(b->m) != n) bad("B has the wrong number of rows");
    QMat x(n, fmpq_mat_ncols(b->m));
    // FLINT's solve does not decide singularity when B has no columns: decide it by rank.
    if (n > 0 && fmpq_mat_ncols(b->m) == 0) {
      QMat red(n, n);
      if (fmpq_mat_rref(red.m, a->m) < n) return EFR_SINGULAR;
    }
    if (n > 0 && fmpq_mat_ncols(b->m) > 0 && !fmpq_mat_solve(x.m, a->m, b->m)) return EFR_SINGULAR;
    Writer w; w.dense(x.m); w.out(X);
    return EFR_OK;
  });
}

// Symmetric fraction-free (Bareiss) elimination with diagonal pivots: denominators cleared (A = B/den);
// at each stage the pivot is the remainder's nonzero diagonal entry of smallest index; a negative one ends NEG_PIVOT;
// when every remaining diagonal entry is zero the remainder must be entirely zero, else ZERO_DIAG_NONZERO_ROW;
// P = the pivot rows (increasing), K = [-B_PP^{-1} B_PN ; 1] on the rows (P ; not P).
int efr_ldlt_psd(const uint8_t *A, int64_t alen, int32_t *verdict, int64_t *where_i, int64_t *where_j,
                 efr_buf *pivot_rows, efr_buf *K, char *err, int64_t errlen) {
  return guarded("efr_ldlt_psd", err, errlen, {pivot_rows, K}, [&]() {
    *verdict = -1; *where_i = -1; *where_j = -1;
    Reader ra(A, alen);
    auto a = read_dense(ra);
    ra.done();
    slong n = fmpq_mat_nrows(a->m);
    if (fmpq_mat_ncols(a->m) != n) bad("matrix is not square");
    for (slong i = 0; i < n; i++)
      for (slong j = i + 1; j < n; j++)
        if (!fmpq_equal(fmpq_mat_entry(a->m, i, j), fmpq_mat_entry(a->m, j, i)))
          bad("matrix is not symmetric at (" + std::to_string(i) + ", " + std::to_string(j) + ")");
    ZMat B(n, n);
    Z den;
    if (n) fmpq_mat_get_fmpz_mat_matwise(B.m, den.v, a->m);
    ZMat M(n, n);
    fmpz_mat_set(M.m, B.m);
    auto e = [&](slong i, slong j) { return i <= j ? fmpz_mat_entry(M.m, i, j) : fmpz_mat_entry(M.m, j, i); };
    std::vector<slong> rem(n);
    for (slong i = 0; i < n; i++) rem[i] = i;
    std::vector<int64_t> piv;
    Z prev, t1, t2;
    fmpz_one(prev.v);
    while (true) {
      slong p = -1;
      size_t at = 0;
      for (size_t s = 0; s < rem.size(); s++)
        if (!fmpz_is_zero(e(rem[s], rem[s]))) { p = rem[s]; at = s; break; }
      if (p < 0) {
        for (size_t s = 0; s < rem.size(); s++)
          for (size_t u = s + 1; u < rem.size(); u++)
            if (!fmpz_is_zero(e(rem[s], rem[u]))) {
              *verdict = EFR_ZERO_DIAG_NONZERO_ROW; *where_i = rem[s]; *where_j = rem[u];
              return EFR_OK;
            }
        break;
      }
      if (fmpz_sgn(e(p, p)) < 0) { *verdict = EFR_NEG_PIVOT; *where_i = p; return EFR_OK; }
      rem.erase(rem.begin() + at);
      piv.push_back(p);
      fmpz *pp = e(p, p);
      for (size_t s = 0; s < rem.size(); s++) {
        slong i = rem[s];
        fmpz *ip = e(i, p);
        for (size_t u = s; u < rem.size(); u++) {
          slong j = rem[u];
          fmpz *ij = e(i, j);
          fmpz_mul(t1.v, pp, ij);
          fmpz_mul(t2.v, ip, e(p, j));
          fmpz_sub(t1.v, t1.v, t2.v);
          fmpz_divexact(ij, t1.v, prev.v);
        }
      }
      fmpz_set(prev.v, pp);
    }
    std::sort(piv.begin(), piv.end());
    slong r = (slong)piv.size();
    std::vector<slong> nonp;
    {
      std::vector<char> isp(n, 0);
      for (int64_t x : piv) isp[x] = 1;
      for (slong i = 0; i < n; i++) if (!isp[i]) nonp.push_back(i);
    }
    slong k = n - r;
    QMat Km(n, k);
    if (k > 0) {
      for (slong c = 0; c < k; c++) fmpq_one(fmpq_mat_entry(Km.m, nonp[c], c));
      if (r > 0) {
        ZMat Bpp(r, r), Bpn(r, k);
        for (slong i = 0; i < r; i++) {
          for (slong j = 0; j < r; j++) fmpz_set(fmpz_mat_entry(Bpp.m, i, j), fmpz_mat_entry(B.m, piv[i], piv[j]));
          for (slong j = 0; j < k; j++) fmpz_set(fmpz_mat_entry(Bpn.m, i, j), fmpz_mat_entry(B.m, piv[i], nonp[j]));
        }
        QMat X(r, k);
        if (!fmpq_mat_solve_fmpz_mat(X.m, Bpp.m, Bpn.m)) bad("internal: pivot block singular", EFR_SINGULAR);
        for (slong i = 0; i < r; i++)
          for (slong j = 0; j < k; j++) fmpq_neg(fmpq_mat_entry(Km.m, piv[i], j), fmpq_mat_entry(X.m, i, j));
      }
    }
    *verdict = (k == 0) ? EFR_PD : EFR_PSD;
    Writer wp; wp.ints(piv); wp.out(pivot_rows);
    Writer wk; wk.dense(Km.m); wk.out(K);
    return EFR_OK;
  });
}

// Positive definiteness by LDL^T in ball arithmetic at `prec` bits: the matrix's entries become balls that contain
// them exactly, and every operation's ball contains the exact result, so each pivot's ball contains the exact pivot
// d_j = det(A_[0..j]) / det(A_[0..j-1]). Verdict EFR_PD: every pivot ball is positive, a proof that A is positive definite.
// EFR_NEG_PIVOT (where_i = j): the pivots before j are positive and d_j's ball is negative, a proof that A is not (a
// leading minor is negative). EFR_UNDECIDED (where_i = j): d_j's ball contains 0; more precision, or the exact test.
// Left-looking (Crout) order: d_j = a_jj - sum_k l_jk w_jk, w_ij = a_ij - sum_k l_ik w_jk, l_ij = w_ij / d_j (k < j), each
// sum one arb_dot. Cost n^3/6 ball multiply-adds, independent of the size of the entries' numerators and denominators.
int efr_pd_balls(const uint8_t *A, int64_t alen, int64_t prec, int32_t *verdict, int64_t *where_i, char *err, int64_t errlen) {
  return guarded("efr_pd_balls", err, errlen, {}, [&]() {
    *verdict = -1; *where_i = -1;
    if (prec < 2 || prec > (int64_t)1 << 24) bad("precision out of range");
    Reader ra(A, alen);
    auto a = read_dense(ra);
    ra.done();
    slong n = fmpq_mat_nrows(a->m);
    if (fmpq_mat_ncols(a->m) != n) bad("matrix is not square");
    for (slong i = 0; i < n; i++)
      for (slong j = i + 1; j < n; j++)
        if (!fmpq_equal(fmpq_mat_entry(a->m, i, j), fmpq_mat_entry(a->m, j, i)))
          bad("matrix is not symmetric at (" + std::to_string(i) + ", " + std::to_string(j) + ")");
    struct BMat {
      arb_mat_t m;
      explicit BMat(slong n) { arb_mat_init(m, n, n); }
      ~BMat() { arb_mat_clear(m); }
    } L(n), W(n);  // row i of L: l_i0 .. l_i(i-1); row i of W: w_i0 .. w_i(i-1) (w_ik = l_ik d_k)
    arb_t ajj, d, aij;
    arb_init(ajj); arb_init(d); arb_init(aij);
    int32_t v = EFR_PD;
    for (slong j = 0; j < n && v == EFR_PD; j++) {
      arb_set_fmpq(ajj, fmpq_mat_entry(a->m, j, j), prec);
      arb_dot(d, ajj, 1, arb_mat_entry(L.m, j, 0), 1, arb_mat_entry(W.m, j, 0), 1, j, prec);
      if (!arb_is_positive(d)) { v = arb_is_negative(d) ? EFR_NEG_PIVOT : EFR_UNDECIDED; *where_i = j; break; }
      for (slong i = j + 1; i < n; i++) {
        arb_set_fmpq(aij, fmpq_mat_entry(a->m, i, j), prec);
        arb_ptr w = arb_mat_entry(W.m, i, j);
        arb_dot(w, aij, 1, arb_mat_entry(L.m, i, 0), 1, arb_mat_entry(W.m, j, 0), 1, j, prec);
        arb_div(arb_mat_entry(L.m, i, j), w, d, prec);
      }
    }
    arb_clear(ajj); arb_clear(d); arb_clear(aij);
    *verdict = v;
    return EFR_OK;
  });
}

int efr_congruences(const uint8_t *W, int64_t wlen, int64_t count, const uint8_t *S, int64_t slen, efr_buf *out,
                    char *err, int64_t errlen) {
  return guarded("efr_congruences", err, errlen, {out}, [&]() {
    Reader rw(W, wlen);
    Sparse w;
    read_sparse(rw, w, false);
    rw.done();
    int64_t n = w.rows, k = w.cols;
    // rows of W: (column, value) lists
    std::vector<std::vector<std::pair<int64_t, const fmpq *>>> wr(n);
    for (auto &x : w.e) wr[x.i].push_back({x.j, &x.v});
    if (count < 0) bad("negative count");
    Reader rs(S, slen);
    Writer o;
    o.i64(count);
    std::unordered_map<uint64_t, size_t> idx;
    std::vector<fmpq> acc;
    Q term;
    for (int64_t m = 0; m < count; m++) {
      Sparse s;
      int64_t blen = rs.i64();
      const uint8_t *bp = rs.take(blen);
      Reader rb(bp, blen);
      read_sparse(rb, s, true);
      rb.done();
      if (s.rows != n || s.cols != n) bad("matrix " + std::to_string(m) + " is not n x n with n the rows of W");
      idx.clear();
      auto add = [&](int64_t a, int64_t c, const fmpq_t v) {
        if (a > c) std::swap(a, c);
        uint64_t key = (uint64_t)a * (uint64_t)k + (uint64_t)c;
        auto it = idx.find(key);
        if (it == idx.end()) {
          idx.emplace(key, acc.size());
          acc.emplace_back();
          fmpq_init(&acc.back());
          fmpq_set(&acc.back(), v);
        } else {
          fmpq_add(&acc[it->second], &acc[it->second], v);
        }
      };
      for (auto &x : s.e) {
        if (x.i == x.j) {
          auto &ri = wr[x.i];
          for (size_t u = 0; u < ri.size(); u++)
            for (size_t v = u; v < ri.size(); v++) {
              fmpq_mul(term.v, &x.v, ri[u].second);
              fmpq_mul(term.v, term.v, ri[v].second);
              add(ri[u].first, ri[v].first, term.v);
            }
        } else {
          for (auto &a : wr[x.i])
            for (auto &c : wr[x.j]) {
              fmpq_mul(term.v, &x.v, a.second);
              fmpq_mul(term.v, term.v, c.second);
              if (a.first == c.first) fmpq_mul_2exp(term.v, term.v, 1);
              add(a.first, c.first, term.v);
            }
        }
      }
      std::vector<std::pair<uint64_t, size_t>> keys(idx.begin(), idx.end());
      std::sort(keys.begin(), keys.end());
      Writer one;
      one.i64(k); one.i64(k);
      int64_t nnz = 0;
      for (auto &kv : keys) if (!fmpq_is_zero(&acc[kv.second])) nnz++;
      one.i64(nnz);
      for (auto &kv : keys) {
        const fmpq *v = &acc[kv.second];
        if (fmpq_is_zero(v)) continue;
        one.i64((int64_t)(kv.first / (uint64_t)k));
        one.i64((int64_t)(kv.first % (uint64_t)k));
        one.rat(v);
      }
      for (auto &x : acc) fmpq_clear(&x);
      acc.clear();
      o.i64((int64_t)one.b.size());
      o.b.insert(o.b.end(), one.b.begin(), one.b.end());
    }
    rs.done();
    o.out(out);
    return EFR_OK;
  });
}

static int rank_mod_p_impl(uint64_t p, int64_t rows, int64_t cols, int64_t nnz, const int64_t *ii, const int64_t *jj,
                   const uint64_t *vv, int64_t *rank, int64_t *pivot_cols, int64_t *pivot_rows, bool units_first,
                   char *err, int64_t errlen) {
  return guarded("efr_rank_mod_p", err, errlen, {}, [&]() {
    *rank = 0;
    if (p < 3 || p >> 63) bad("p must be an odd prime below 2^63");
    if (!n_is_prime(p)) bad("p is not prime");
    check_shape(rows, cols);
    if (nnz < 0) bad("negative nnz");
    nmod_t mod;
    nmod_init(&mod, p);
    // the entries ordered by row (a counting sort: stable, linear)
    std::vector<int64_t> start(rows + 1, 0), order(nnz);
    for (int64_t t = 0; t < nnz; t++) {
      if (ii[t] < 0 || ii[t] >= rows || jj[t] < 0 || jj[t] >= cols) bad("entry index out of range");
      if (vv[t] >= p) bad("entry not reduced modulo p");
      start[ii[t] + 1]++;
    }
    for (int64_t i = 0; i < rows; i++) start[i + 1] += start[i];
    {
      std::vector<int64_t> at(start.begin(), start.end() - 1);
      for (int64_t t = 0; t < nnz; t++) order[at[ii[t]]++] = t;
    }
    std::vector<uint64_t> row(cols);
    // rows proportional to an earlier one are skipped without elimination (many matrix entries can be the same
    // variable: at 800 rows most rows are such repeats). Compared exactly: the normalized rows are kept, the hash only finds them.
    typedef std::vector<std::pair<int64_t, uint64_t>> SRow;      // a row's nonzeros, scaled to a leading 1
    SRow cur;
    std::vector<SRow> seen;
    std::vector<int64_t> seen_i;
    std::unordered_multimap<uint64_t, size_t> seen_ix;
    std::vector<int64_t> cols_of;
    for (int64_t i = 0; i < rows; i++) {
      if (start[i] == start[i + 1]) continue;
      cols_of.clear();
      for (int64_t t = start[i]; t < start[i + 1]; t++) {
        int64_t j = jj[order[t]];
        row[j] = nmod_add(row[j], vv[order[t]], mod);   // row is zero on entry
        cols_of.push_back(j);
      }
      std::sort(cols_of.begin(), cols_of.end());
      cols_of.erase(std::unique(cols_of.begin(), cols_of.end()), cols_of.end());
      cur.clear();
      for (int64_t j : cols_of) { if (row[j]) cur.push_back({j, row[j]}); row[j] = 0; }
      if (cur.empty()) continue;
      uint64_t lead = cur[0].second, h = 1469598103934665603ULL;
      if (lead != 1) { uint64_t inv = n_invmod(lead, p); for (auto &x : cur) x.second = nmod_mul(x.second, inv, mod); }
      for (auto &x : cur) { h = (h ^ (uint64_t)x.first) * 1099511628211ULL; h ^= h >> 29; h = (h ^ x.second) * 1099511628211ULL; h ^= h >> 32; }
      bool repeat = false;
      for (auto r = seen_ix.equal_range(h); r.first != r.second; ++r.first) if (seen[r.first->second] == cur) { repeat = true; break; }
      if (repeat) continue;
      seen_ix.emplace(h, seen.size());
      seen.push_back(cur);
      seen_i.push_back(i);
    }
    std::vector<int64_t> pivrow(cols, -1);          // pivot column -> index into basis
    std::vector<std::vector<uint64_t>> basis;       // rows with a 1 at their pivot, zeros before it
    // units_first: the rows with a single nonzero are pivots at no cost, so they are taken first and their columns
    // dropped from all other rows (many variables are a matrix entry by themselves). The pivot columns are those of the row
    // space whatever the order; the pivot rows are then these rows first, the others after them.
    int64_t units = 0;
    if (units_first) {
      std::vector<char> unit(cols, 0);
      for (size_t u = 0; u < seen.size(); u++) if (seen[u].size() == 1) {
        unit[seen[u][0].first] = 1;
        if (pivot_rows) pivot_rows[units] = seen_i[u];
        pivot_cols[units++] = seen[u][0].first;      // in order of rows; sorted at the end
      }
      if (units) {
        size_t kept = 0;
        for (size_t u = 0; u < seen.size(); u++) {
          SRow rest;
          for (auto &x : seen[u]) if (!unit[x.first]) rest.push_back(x);
          if (!rest.empty()) { seen[kept] = std::move(rest); seen_i[kept++] = seen_i[u]; }
        }
        seen.resize(kept);
      }
    }
    // reduce `row` by the basis; the first column left nonzero, or cols if it is in the span
    auto eliminate = [&]() {
      for (int64_t c = 0; c < cols; c++) {
        if (row[c] == 0) continue;
        if (pivrow[c] < 0) return c;
        const std::vector<uint64_t> &br = basis[pivrow[c]];
        _nmod_vec_scalar_addmul_nmod(row.data() + c, br.data() + c, cols - c, nmod_neg(row[c], mod), mod);
      }
      return cols;
    };
    // rows are taken in order, but a run of g rows is first tested at once, by one random combination of them: if it
    // is in the span, all g are (up to a chance 1/p), and the run is skipped. g doubles while runs are skipped and is halved
    // down to the row that raises the rank, so the pivots are those of the row-by-row elimination. Not for small primes.
    // The result is a lower bound of the rank in any case; the callers confirm the dependences exactly.
    const bool runs = p >> 40;
    uint64_t rnd = 0x9E3779B97F4A7C15ULL;
    auto next = [&]() { rnd ^= rnd << 13; rnd ^= rnd >> 7; rnd ^= rnd << 17; return rnd % p; };
    size_t pos = 0, g = 1;
    while (pos < seen.size() && (int64_t)basis.size() + units < cols) {
      size_t len = std::min(g, seen.size() - pos);
      if (len == 1) for (auto &x : seen[pos]) row[x.first] = x.second;
      else for (size_t u = pos; u < pos + len; u++) {
        uint64_t f = next();
        for (auto &x : seen[u]) row[x.first] = nmod_add(row[x.first], nmod_mul(f, x.second, mod), mod);
      }
      int64_t c = eliminate();
      if (c == cols) { pos += len; if (runs) g = std::min<size_t>(2 * len, 1024); }
      else if (len > 1) g = len / 2;
      else {
        _nmod_vec_scalar_mul_nmod(row.data() + c, row.data() + c, cols - c, n_invmod(row[c], p), mod);
        pivrow[c] = (int64_t)basis.size();
        if (pivot_rows) pivot_rows[units + basis.size()] = seen_i[pos];
        basis.push_back(row);
        pos++;
      }
      std::fill(row.begin(), row.end(), 0);
    }
    int64_t r = units;
    for (int64_t c = 0; c < cols; c++) if (pivrow[c] >= 0) pivot_cols[r++] = c;
    std::sort(pivot_cols, pivot_cols + r);
    *rank = r;
    return EFR_OK;
  });
}

int efr_rank_mod_p(uint64_t p, int64_t rows, int64_t cols, int64_t nnz, const int64_t *ii, const int64_t *jj,
                   const uint64_t *vv, int64_t *rank, int64_t *pivot_cols, char *err, int64_t errlen) {
  return rank_mod_p_impl(p, rows, cols, nnz, ii, jj, vv, rank, pivot_cols, nullptr, false, err, errlen);
}

int efr_rank_mod_p_rows(uint64_t p, int64_t rows, int64_t cols, int64_t nnz, const int64_t *ii, const int64_t *jj,
                        const uint64_t *vv, int64_t *rank, int64_t *pivot_cols, int64_t *pivot_rows,
                        int64_t units_first, char *err, int64_t errlen) {
  return rank_mod_p_impl(p, rows, cols, nnz, ii, jj, vv, rank, pivot_cols, pivot_rows, units_first != 0, err, errlen);
}

}  // extern "C"
