#ifndef MEASURE_H
#define MEASURE_H

#include <Rinternals.h>

SEXP measure_whittaker(SEXP y, SEXP w, SEXP lambda);
SEXP measure_als(SEXP y, SEXP lambda, SEXP p, SEXP max_iter);
SEXP measure_prominence(SEXP value, SEXP peaks);

#endif
