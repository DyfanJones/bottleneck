#include <R.h>
#include <Rinternals.h>
#include <stdlib.h>

SEXP C_sieve(SEXP n_) {
  SEXP ni = PROTECT(Rf_coerceVector(n_, INTSXP));
  R_xlen_t len = XLENGTH(ni);
  if (len == 0) Rf_error("argument is of length zero");
  if (len > 1) Rf_error("the condition has length > 1");
  int n = INTEGER(ni)[0];
  if (n == NA_INTEGER) Rf_error("missing value where TRUE/FALSE needed");
  UNPROTECT(1);
  if (n < 2) return Rf_allocVector(INTSXP, 0);
  char *p = (char *) R_alloc((size_t) n + 1, 1);
  for (int i = 0; i <= n; i++) p[i] = 1;
  p[0] = 0; p[1] = 0;
  for (long long i = 2; i * i <= n; i++)
    if (p[i]) for (long long j = i * i; j <= n; j += i) p[j] = 0;
  int count = 0;
  for (int i = 1; i <= n; i++) count += p[i];
  SEXP out = PROTECT(Rf_allocVector(INTSXP, count));
  int k = 0;
  for (int i = 1; i <= n; i++) if (p[i]) INTEGER(out)[k++] = i;
  UNPROTECT(1);
  return out;
}
