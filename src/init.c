#include <R_ext/Rdynload.h>
#include "measure.h"

static const R_CallMethodDef call_methods[] = {
  {"measure_whittaker", (DL_FUNC) &measure_whittaker, 3},
  {"measure_als", (DL_FUNC) &measure_als, 4},
  {"measure_prominence", (DL_FUNC) &measure_prominence, 2},
  {NULL, NULL, 0}
};

void R_init_measure(DllInfo *dll) {
  R_registerRoutines(dll, NULL, call_methods, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
