/*
 * Peak prominence in O(n).
 *
 * The left base of a peak is the lowest point reached before the signal rises
 * above the peak, runs into a missing value, or ends. Ties go to the point
 * nearest the peak. The right base mirrors it.
 *
 * A stack keeps the samples that can still stop a later scan. Each entry also
 * records the lowest point between itself and the entry below, so a scan
 * merges whole stretches instead of revisiting samples.
 */
#include <R.h>
#include <Rinternals.h>
#include "measure.h"

static void scan_bases(const double *value, R_xlen_t n, const int *at_peak,
                       int direction, int *base) {
  double *height = (double *) R_alloc(n, sizeof(double));
  R_xlen_t *lowest = (R_xlen_t *) R_alloc(n, sizeof(R_xlen_t));
  R_xlen_t depth = 0;

  for (R_xlen_t k = 0; k < n; k++) {
    R_xlen_t i = direction > 0 ? k : n - 1 - k;
    if (ISNAN(value[i])) {
      depth = 0;
      continue;
    }
    R_xlen_t low = i;
    while (depth > 0 && height[depth - 1] <= value[i]) {
      depth--;
      if (value[lowest[depth]] < value[low]) {
        low = lowest[depth];
      }
    }
    height[depth] = value[i];
    lowest[depth] = low;
    depth++;
    if (at_peak[i] >= 0) {
      base[at_peak[i]] = (int) (low + 1);
    }
  }
}

/* `peaks_` holds one-based, unique positions of non-missing values. */
SEXP measure_prominence(SEXP value_, SEXP peaks_) {
  R_xlen_t n = XLENGTH(value_);
  int count = LENGTH(peaks_);
  const double *value = REAL(value_);
  const int *peaks = INTEGER(peaks_);

  int *at_peak = (int *) R_alloc(n, sizeof(int));
  for (R_xlen_t i = 0; i < n; i++) {
    at_peak[i] = -1;
  }
  for (int k = 0; k < count; k++) {
    at_peak[peaks[k] - 1] = k;
  }

  SEXP left = PROTECT(allocVector(INTSXP, count));
  SEXP right = PROTECT(allocVector(INTSXP, count));
  scan_bases(value, n, at_peak, 1, INTEGER(left));
  scan_bases(value, n, at_peak, -1, INTEGER(right));

  SEXP out = PROTECT(allocVector(VECSXP, 2));
  SET_VECTOR_ELT(out, 0, left);
  SET_VECTOR_ELT(out, 1, right);
  UNPROTECT(3);
  return out;
}
