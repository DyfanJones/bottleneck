#include <R.h>
#include <Rinternals.h>

// findInterval(v, x, all.inside = TRUE): index in 1..nx-1, or NA for NA input.
static int interval(double v, const double *x, int nx) {
  if (ISNAN(v)) return NA_INTEGER;
  int lo = 1, hi = nx;               // x[lo-1] <= v < x[hi-1]
  if (v < x[0]) return 1;
  if (v >= x[nx - 1]) return nx - 1;
  while (hi - lo > 1) {
    int mid = (lo + hi) / 2;
    if (v >= x[mid - 1]) lo = mid; else hi = mid;
  }
  return lo;
}

SEXP C_bilinear(SEXP x_, SEXP y_, SEXP z_, SEXP xi_, SEXP yi_) {
  if (XLENGTH(xi_) > 0) {
    if (!Rf_isNumeric(xi_) || !Rf_isNumeric(yi_)) Rf_error("'x' must be numeric");
    if (!Rf_isNumeric(x_) || !Rf_isNumeric(y_)) Rf_error("'vec' must be numeric");
  }
  SEXP x = PROTECT(Rf_coerceVector(x_, REALSXP)), y = PROTECT(Rf_coerceVector(y_, REALSXP));
  SEXP z = PROTECT(Rf_coerceVector(z_, REALSXP));
  SEXP xi = PROTECT(Rf_coerceVector(xi_, REALSXP)), yi = PROTECT(Rf_coerceVector(yi_, REALSXP));
  int nx = (int) XLENGTH(x), ny = (int) XLENGTH(y);
  if (!Rf_isMatrix(z_)) Rf_error("incorrect number of dimensions");
  int nr = Rf_nrows(z_), nc = Rf_ncols(z_);
  R_xlen_t n = XLENGTH(xi);
  if (n > 0 && XLENGTH(yi) < n) Rf_error("subscript out of bounds");
  if (n > 0 && (nx < 2 || ny < 2)) Rf_error("bottleneck: grid needs at least two points per axis");
  // findInterval() insists on a sorted grid without missing values
  for (int a = 0; n > 0 && a < 2; a++) {
    const double *g = a ? REAL(y) : REAL(x); int ng = a ? ny : nx;
    for (int q = 0; q < ng; q++)
      if (ISNAN(g[q]) || (q > 0 && g[q] < g[q - 1]))
        Rf_error("'vec' must be sorted non-decreasingly and not contain NAs");
  }
  SEXP out = PROTECT(Rf_allocVector(REALSXP, n));
  const double *px = REAL(x), *py = REAL(y), *pz = REAL(z), *pxi = REAL(xi), *pyi = REAL(yi);
  for (R_xlen_t k = 0; k < n; k++) {
    int i = interval(pxi[k], px, nx), j = interval(pyi[k], py, ny);
    if (i == NA_INTEGER || j == NA_INTEGER) { REAL(out)[k] = NA_REAL; continue; }
    if (i + 1 > nr || j + 1 > nc) Rf_error("subscript out of bounds");
    double tx = (pxi[k] - px[i - 1]) / (px[i] - px[i - 1]);
    double ty = (pyi[k] - py[j - 1]) / (py[j] - py[j - 1]);
    #define Z(a, b) pz[(a - 1) + (R_xlen_t) nr * (b - 1)]
    REAL(out)[k] = Z(i, j) * (1 - tx) * (1 - ty) + Z(i + 1, j) * tx * (1 - ty) +
      Z(i, j + 1) * (1 - tx) * ty + Z(i + 1, j + 1) * tx * ty;
  }
  UNPROTECT(6);
  return out;
}
