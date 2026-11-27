#include <R.h>
#include <Rinternals.h>
#include <string.h>

static int decode(const char *s, int *cp) {
  int n = 0;
  const unsigned char *u = (const unsigned char *) s;
  while (*u) {
    int c = *u, extra = 0;
    if (c >= 0xF0) { c &= 0x07; extra = 3; }
    else if (c >= 0xE0) { c &= 0x0F; extra = 2; }
    else if (c >= 0xC0) { c &= 0x1F; extra = 1; }
    u++;
    while (extra-- > 0 && *u) { c = (c << 6) | (*u & 0x3F); u++; }
    cp[n++] = c;
  }
  return n;
}

static void check(SEXP a) {
  if (!Rf_isString(a) || XLENGTH(a) < 1)
    Rf_error("argument must be a character vector of length 1");
}

SEXP C_edit_distance(SEXP a, SEXP b) {
  check(a); check(b);
  if (XLENGTH(a) > 1 || XLENGTH(b) > 1)
    Rf_warning("argument should be a character vector of length 1\nall but the first element will be ignored");
  int na = STRING_ELT(a, 0) == NA_STRING, nb = STRING_ELT(b, 0) == NA_STRING;
  const char *sa = na ? "" : Rf_translateCharUTF8(STRING_ELT(a, 0));
  const char *sb = nb ? "" : Rf_translateCharUTF8(STRING_ELT(b, 0));
  int n = na ? 1 : (int) strlen(sa), m = nb ? 1 : (int) strlen(sb);
  int *x = (int *) R_alloc(n + 1, sizeof(int)), *y = (int *) R_alloc(m + 1, sizeof(int));
  if (!na) n = decode(sa, x); 
  if (!nb) m = decode(sb, y);
  if (n == 0) return Rf_ScalarInteger(m);
  if (m == 0) return Rf_ScalarInteger(n);
  if (na || nb) Rf_error("missing value where TRUE/FALSE needed");
  int *prev = (int *) R_alloc(m + 1, sizeof(int)), *cur = (int *) R_alloc(m + 1, sizeof(int));
  for (int j = 0; j <= m; j++) prev[j] = j;
  for (int i = 1; i <= n; i++) {
    cur[0] = i;
    for (int j = 1; j <= m; j++) {
      int cost = x[i - 1] == y[j - 1] ? 0 : 1;
      int v = prev[j] + 1, w = cur[j - 1] + 1, u = prev[j - 1] + cost;
      if (w < v) v = w;
      if (u < v) v = u;
      cur[j] = v;
    }
    int *t = prev; prev = cur; cur = t;
  }
  return Rf_ScalarInteger(prev[m]);
}
