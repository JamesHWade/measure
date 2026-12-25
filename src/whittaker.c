/*
 * Whittaker smoothing with a second-difference penalty.
 *
 * Minimises sum(w * (y - z)^2) + lambda * sum(diff(z, differences = 2)^2) as a
 * least-squares problem with rows sqrt(w[i]) * z[i] = sqrt(w[i]) * y[i] and
 * sqrt(lambda) * (z[i] - 2 z[i+1] + z[i+2]) = 0. Givens rotations reduce it to
 * an upper-triangular system of bandwidth three in O(n) time and memory.
 *
 * The normal equations W + lambda * D'D are never formed. Their condition
 * number is the square of the one here, and with a large lambda and small
 * weights they lose the affine part of the solution.
 */
#include <math.h>
#include <R.h>
#include <Rinternals.h>
#include "measure.h"

/* Rotate row b into row a so that b[0] becomes zero. Rows hold `width`
 * coefficients followed by the right-hand side. */
static inline void rotate(double *a, double *b, int width) {
  if (b[0] == 0.0) {
    return;
  }
  double scale = fmax(fabs(a[0]), fabs(b[0]));
  double u = a[0] / scale, v = b[0] / scale;
  double norm = sqrt(u * u + v * v);
  double c = u / norm, s = v / norm;
  a[0] = scale * norm;
  b[0] = 0.0;
  for (int k = 1; k <= width; k++) {
    double t = c * a[k] + s * b[k];
    b[k] = c * b[k] - s * a[k];
    a[k] = t;
  }
}

/*
 * `r` holds 4 values per point: the three coefficients of the triangular
 * factor and the transformed right-hand side. Needs n >= 3 and at least two
 * positive weights. Returns 0, or 1 when the solution is not finite.
 */
static int whittaker_solve(const double *y, const double *w, double lambda,
                           R_xlen_t n, double *r, double *z) {
  double penalty = sqrt(lambda);
  /* Rows carried forward: `first` covers columns i, i+1 and `second` covers
   * column i+1 only. */
  double first[3] = {0.0, 0.0, 0.0};
  double second[2] = {0.0, 0.0};

  for (R_xlen_t i = 0; i < n; i++) {
    double row[4] = {first[0], first[1], 0.0, first[2]};
    double next[3] = {second[0], 0.0, second[1]};
    double root = sqrt(w[i]);
    double data[4] = {root, 0.0, 0.0, root == 0.0 ? 0.0 : root * y[i]};
    rotate(row, data, 3);
    double leftover[3] = {data[1], data[2], data[3]};
    rotate(next, leftover, 2);

    if (i < n - 2) {
      double bend[4] = {penalty, -2.0 * penalty, penalty, 0.0};
      rotate(row, bend, 3);
      double rest[3] = {bend[1], bend[2], bend[3]};
      rotate(next, rest, 2);
      second[0] = rest[1];
      second[1] = rest[2];
    } else {
      second[0] = 0.0;
      second[1] = 0.0;
    }
    first[0] = next[0];
    first[1] = next[1];
    first[2] = next[2];

    double *out = r + 4 * i;
    out[0] = row[0];
    out[1] = row[1];
    out[2] = row[2];
    out[3] = row[3];
  }

  for (R_xlen_t i = n - 1; i >= 0; i--) {
    const double *row = r + 4 * i;
    double value = row[3];
    if (i + 1 < n) {
      value -= row[1] * z[i + 1];
    }
    if (i + 2 < n) {
      value -= row[2] * z[i + 2];
    }
    z[i] = value / row[0];
    if (!R_FINITE(z[i])) {
      return 1;
    }
  }
  return 0;
}

/* Returns NULL when no finite solution exists; the caller reports it. */
SEXP measure_whittaker(SEXP y_, SEXP w_, SEXP lambda_) {
  R_xlen_t n = XLENGTH(y_);
  SEXP z = PROTECT(allocVector(REALSXP, n));
  double *r = (double *) R_alloc(4 * n, sizeof(double));
  int failed = whittaker_solve(REAL(y_), REAL(w_), asReal(lambda_), n, r,
                               REAL(z));
  UNPROTECT(1);
  return failed ? R_NilValue : z;
}

/*
 * Asymmetric least squares: refit with weight p above the baseline and 1 - p
 * below it until the baseline stops moving. Returns NULL without a finite
 * solution.
 */
SEXP measure_als(SEXP y_, SEXP lambda_, SEXP p_, SEXP max_iter_) {
  R_xlen_t n = XLENGTH(y_);
  const double *y = REAL(y_);
  double lambda = asReal(lambda_), p = asReal(p_);
  int max_iter = asInteger(max_iter_);

  SEXP result = PROTECT(allocVector(REALSXP, n));
  double *baseline = REAL(result);
  double *next = (double *) R_alloc(n, sizeof(double));
  double *w = (double *) R_alloc(n, sizeof(double));
  double *r = (double *) R_alloc(4 * n, sizeof(double));

  double largest = 0.0;
  for (R_xlen_t i = 0; i < n; i++) {
    baseline[i] = y[i];
    w[i] = 1.0;
    largest = fmax(largest, fabs(y[i]));
  }
  double tolerance = 1e-6 * (largest + 1e-10);

  for (int iter = 0; iter < max_iter; iter++) {
    R_CheckUserInterrupt();
    if (whittaker_solve(y, w, lambda, n, r, next)) {
      UNPROTECT(1);
      return R_NilValue;
    }
    double change = 0.0;
    for (R_xlen_t i = 0; i < n; i++) {
      change = fmax(change, fabs(next[i] - baseline[i]));
      baseline[i] = next[i];
      w[i] = y[i] - next[i] > 0.0 ? p : 1.0 - p;
    }
    if (change < tolerance) {
      break;
    }
  }
  UNPROTECT(1);
  return result;
}
