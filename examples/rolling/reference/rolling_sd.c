#include <R.h>
#include <Rinternals.h>
#include <math.h>

SEXP C_rolling_sd(SEXP x_, SEXP k_) {
  SEXP x = PROTECT(Rf_coerceVector(x_, REALSXP));
  double kd = Rf_asReal(k_);
  if (ISNAN(kd)) Rf_error("missing value where TRUE/FALSE needed");
  R_xlen_t n = XLENGTH(x);
  SEXP out = PROTECT(Rf_allocVector(REALSXP, n));
  double *o = REAL(out);
  for (R_xlen_t i = 0; i < n; i++) o[i] = NA_REAL;
  if (kd < 2 || kd > (double) n) { UNPROTECT(2); return out; }
  R_xlen_t k = (R_xlen_t) kd;
  const double *p = REAL(x);
  for (R_xlen_t i = k - 1; i < n; i++) {
    long double s = 0; int bad = 0;
    for (R_xlen_t j = i - k + 1; j <= i; j++) { if (ISNAN(p[j])) bad = 1; s += p[j]; }
    if (bad) { o[i] = ISNA(p[i]) ? NA_REAL : R_NaN; continue; }
    long double mean = s / k, ss = 0;
    for (R_xlen_t j = i - k + 1; j <= i; j++) ss += (p[j] - mean) * (p[j] - mean);
    o[i] = sqrt((double) (ss / (k - 1)));
  }
  UNPROTECT(2);
  return out;
}
