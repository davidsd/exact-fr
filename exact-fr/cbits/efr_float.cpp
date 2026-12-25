// efr_float.cpp: the floating-point routines of exact-fr. Proposals only: nothing the reducer proves depends on their accuracy, since every
// candidate they lead to is checked exactly.
//
// Double precision is enough here: the solver's accuracy enters through the point it returns, not through these routines,
// and they only have to separate the eigenvalues that are zero from the others.
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <numeric>
#include <vector>

#include "efr_guard.h"
#include "efr_kernel.h"

extern "C" {

// Cyclic Jacobi on a symmetric n x n matrix (row-major). values ascending; vectors row-major, column j the j-th vector.
int efr_sym_eigen_d(int64_t n, const double *a_in, double *values, double *vectors) {
  return without_exceptions("efr_sym_eigen_d", [&]() -> int {
    if (n < 0) return EFR_BAD_INPUT;
    if (n == 0) return EFR_OK;
    std::vector<double> a(a_in, a_in + n * n), v(n * n, 0.0);
    for (int64_t i = 0; i < n; i++) v[i * n + i] = 1.0;
    auto A = [&](int64_t i, int64_t j) -> double & { return a[i * n + j]; };
    for (int sweep = 0; sweep < 100; sweep++) {
      double off = 0, tot = 0;
      for (int64_t i = 0; i < n; i++)
        for (int64_t j = 0; j < n; j++) { tot += A(i, j) * A(i, j); if (i != j) off += A(i, j) * A(i, j); }
      if (off <= 1e-32 * tot || off == 0) break;
      for (int64_t p = 0; p < n - 1; p++)
        for (int64_t q = p + 1; q < n; q++) {
          double apq = A(p, q);
          if (apq == 0) continue;
          double app = A(p, p), aqq = A(q, q);
          if (std::fabs(apq) < 1e-300) continue;
          double theta = (aqq - app) / (2 * apq);
          double t = (theta >= 0 ? 1.0 : -1.0) / (std::fabs(theta) + std::sqrt(theta * theta + 1));
          double c = 1 / std::sqrt(t * t + 1), s = t * c;
          for (int64_t k = 0; k < n; k++) {
            double akp = A(k, p), akq = A(k, q);
            A(k, p) = c * akp - s * akq;
            A(k, q) = s * akp + c * akq;
          }
          for (int64_t k = 0; k < n; k++) {
            double apk = A(p, k), aqk = A(q, k);
            A(p, k) = c * apk - s * aqk;
            A(q, k) = s * apk + c * aqk;
          }
          for (int64_t k = 0; k < n; k++) {
            double vkp = v[k * n + p], vkq = v[k * n + q];
            v[k * n + p] = c * vkp - s * vkq;
            v[k * n + q] = s * vkp + c * vkq;
          }
        }
    }
    std::vector<int64_t> ord(n);
    std::iota(ord.begin(), ord.end(), 0);
    std::sort(ord.begin(), ord.end(), [&](int64_t x, int64_t y) { return A(x, x) < A(y, y); });
    for (int64_t j = 0; j < n; j++) {
      values[j] = A(ord[j], ord[j]);
      for (int64_t k = 0; k < n; k++) vectors[k * n + j] = v[k * n + ord[j]];
    }
    return EFR_OK;
  });
}

// One-sided (Hestenes) Jacobi on an r x u matrix (row-major): singular values descending, right singular vectors as the
// rows of vt (row-major u x u). Accurate singular values without forming A^T A.
int efr_svd_right_d(int64_t r, int64_t u, const double *a_in, double *sing, double *vt) {
  return without_exceptions("efr_svd_right_d", [&]() -> int {
    if (r < 0 || u < 0) return EFR_BAD_INPUT;
    if (u == 0) return EFR_OK;
    std::vector<double> c(r * u), v(u * u, 0.0);   // c column-major: column j at c[j*r]
    for (int64_t i = 0; i < r; i++)
      for (int64_t j = 0; j < u; j++) c[j * r + i] = a_in[i * u + j];
    for (int64_t j = 0; j < u; j++) v[j * u + j] = 1.0;   // v column-major too
    for (int sweep = 0; sweep < 60; sweep++) {
      bool rotated = false;
      for (int64_t p = 0; p < u - 1; p++)
        for (int64_t q = p + 1; q < u; q++) {
          double *cp = &c[p * r], *cq = &c[q * r];
          double al = 0, be = 0, ga = 0;
          for (int64_t i = 0; i < r; i++) { al += cp[i] * cp[i]; be += cq[i] * cq[i]; ga += cp[i] * cq[i]; }
          if (ga == 0 || std::fabs(ga) <= 1e-15 * std::sqrt(al * be)) continue;
          rotated = true;
          double zeta = (be - al) / (2 * ga);
          double t = (zeta >= 0 ? 1.0 : -1.0) / (std::fabs(zeta) + std::sqrt(1 + zeta * zeta));
          double cs = 1 / std::sqrt(1 + t * t), sn = cs * t;
          for (int64_t i = 0; i < r; i++) {
            double x = cp[i], y = cq[i];
            cp[i] = cs * x - sn * y;
            cq[i] = sn * x + cs * y;
          }
          double *vp = &v[p * u], *vq = &v[q * u];
          for (int64_t i = 0; i < u; i++) {
            double x = vp[i], y = vq[i];
            vp[i] = cs * x - sn * y;
            vq[i] = sn * x + cs * y;
          }
        }
      if (!rotated) break;
    }
    std::vector<double> nrm(u);
    for (int64_t j = 0; j < u; j++) {
      double s = 0;
      for (int64_t i = 0; i < r; i++) s += c[j * r + i] * c[j * r + i];
      nrm[j] = std::sqrt(s);
    }
    std::vector<int64_t> ord(u);
    std::iota(ord.begin(), ord.end(), 0);
    std::sort(ord.begin(), ord.end(), [&](int64_t x, int64_t y) { return nrm[x] > nrm[y]; });
    for (int64_t k = 0; k < u; k++) {
      sing[k] = nrm[ord[k]];
      for (int64_t i = 0; i < u; i++) vt[k * u + i] = v[ord[k] * u + i];
    }
    return EFR_OK;
  });
}

}  // extern "C"
