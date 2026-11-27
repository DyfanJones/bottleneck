impls <- list(
  savvy = list(
    code = c(
      "use savvy::{savvy, savvy_err, NotAvailableValue, OwnedRealSexp, Sexp, TypedSexp};",
      "",
      "#[savvy]",
      "fn running_mean_rs(x: Sexp, k: Sexp) -> savvy::Result<savvy::Sexp> {",
      "    let xs: Vec<f64> = match x.into_typed() {",
      "        TypedSexp::Real(v) => v.to_vec(),",
      "        TypedSexp::Integer(v) => v",
      "            .iter()",
      "            .map(|&i| if i.is_na() { f64::na() } else { i as f64 })",
      "            .collect(),",
      "        _ => return Err(savvy_err!(\"`x` must be numeric\")),",
      "    };",
      "    let kk = match k.into_typed() {",
      "        TypedSexp::Real(v) => v.as_slice().first().copied().unwrap_or(0.0),",
      "        TypedSexp::Integer(v) => v.as_slice().first().map_or(0.0, |&i| i as f64),",
      "        _ => return Err(savvy_err!(\"`k` must be numeric\")),",
      "    };",
      "    if kk < 1.0 {",
      "        return Err(savvy_err!(\"`k` must be >= 1\"));",
      "    }",
      "    let kk = kk as usize;",
      "    let n = xs.len();",
      "    let mut out = OwnedRealSexp::new(n)?;",
      "    for i in 0..n {",
      "        out.set_na(i)?;",
      "    }",
      "    if n >= kk {",
      "        for i in (kk - 1)..n {",
      "            let mut s = 0.0;",
      "            for j in (i + 1 - kk)..=i {",
      "                s += xs[j];",
      "            }",
      "            out[i] = s / kk as f64;",
      "        }",
      "    }",
      "    Ok(out.into())",
      "}")),
  extendr = list(
    code = c(
      "use extendr_api::prelude::*;",
      "",
      "#[extendr]",
      "fn running_mean_rs(x: Robj, k: Robj) -> extendr_api::Result<Doubles> {",
      "    let xs: Vec<f64> = match x.rtype() {",
      "        Rtype::Doubles => x.as_real_vector().unwrap(),",
      "        Rtype::Integers => x",
      "            .as_integer_vector()",
      "            .unwrap()",
      "            .iter()",
      "            .map(|&i| if i == i32::MIN { f64::na() } else { i as f64 })",
      "            .collect(),",
      "        _ => return Err(Error::Other(\"`x` must be numeric\".into())),",
      "    };",
      "    let kk = match k.as_real().or_else(|| k.as_integer().map(|v| v as f64)) {",
      "        Some(v) => v,",
      "        None => return Err(Error::Other(\"`k` must be numeric\".into())),",
      "    };",
      "    if kk < 1.0 {",
      "        return Err(Error::Other(\"`k` must be >= 1\".into()));",
      "    }",
      "    let kk = kk as usize;",
      "    let n = xs.len();",
      "    let mut out = vec![Rfloat::na(); n];",
      "    if n >= kk {",
      "        for i in (kk - 1)..n {",
      "            let mut s = 0.0;",
      "            for j in (i + 1 - kk)..=i {",
      "                s += xs[j];",
      "            }",
      "            out[i] = Rfloat::from(s / kk as f64);",
      "        }",
      "    }",
      "    Ok(Doubles::from_values(out))",
      "}",
      "",
      "extendr_module! {",
      "    mod running_mean;",
      "    fn running_mean_rs;",
      "}")),
  c = list(
    file = "running_mean.c",
    code = c(
      "#include <R.h>", "#include <Rinternals.h>",
      "SEXP C_running_mean(SEXP x, SEXP k) {",
      "  if (!Rf_isNumeric(x)) Rf_error(\"`x` must be numeric\");",
      "  int kk = Rf_asInteger(k);",
      "  if (kk < 1) Rf_error(\"`k` must be >= 1\");",
      "  x = PROTECT(Rf_coerceVector(x, REALSXP));",
      "  R_xlen_t n = XLENGTH(x);",
      "  SEXP out = PROTECT(Rf_allocVector(REALSXP, n));",
      "  double *o = REAL(out); const double *p = REAL(x);",
      "  for (R_xlen_t i = 0; i < n; i++) o[i] = NA_REAL;",
      "  for (R_xlen_t i = kk - 1; i < n; i++) {",
      "    double s = 0;",
      "    for (R_xlen_t j = i - kk + 1; j <= i; j++) s += p[j];",
      "    o[i] = s / kk;",
      "  }",
      "  UNPROTECT(2);",
      "  return out;",
      "}")),
  cpp11 = list(
    file = "running_mean.cpp",
    code = c(
      "#include <cpp11.hpp>",
      "[[cpp11::register]]",
      "cpp11::writable::doubles running_mean_cpp(SEXP x, SEXP k) {",
      "  if (!Rf_isNumeric(x)) cpp11::stop(\"`x` must be numeric\");",
      "  int kk = Rf_asInteger(k);",
      "  if (kk < 1) cpp11::stop(\"`k` must be >= 1\");",
      "  cpp11::doubles xd(Rf_coerceVector(x, REALSXP));",
      "  R_xlen_t n = xd.size();",
      "  cpp11::writable::doubles out(n);",
      "  for (R_xlen_t i = 0; i < n; i++) out[i] = NA_REAL;",
      "  for (R_xlen_t i = kk - 1; i < n; i++) {",
      "    double s = 0;",
      "    for (R_xlen_t j = i - kk + 1; j <= i; j++) s += xd[j];",
      "    out[i] = s / kk;",
      "  }",
      "  return out;",
      "}")),
  rcpp = list(
    file = "running_mean.cpp",
    code = c(
      "#include <Rcpp.h>",
      "// [[Rcpp::export]]",
      "Rcpp::NumericVector running_mean_cpp(SEXP x, SEXP k) {",
      "  if (!Rf_isNumeric(x)) Rcpp::stop(\"`x` must be numeric\");",
      "  int kk = Rf_asInteger(k);",
      "  if (kk < 1) Rcpp::stop(\"`k` must be >= 1\");",
      "  Rcpp::NumericVector xd(x);",
      "  R_xlen_t n = xd.size();",
      "  Rcpp::NumericVector out(n, NA_REAL);",
      "  for (R_xlen_t i = kk - 1; i < n; i++) {",
      "    double s = 0;",
      "    for (R_xlen_t j = i - kk + 1; j <= i; j++) s += xd[j];",
      "    out[i] = s / kk;",
      "  }",
      "  return out;",
      "}"))
)

scaffold_roundtrip <- function(backend) {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  skip_if_not_installed("pkgbuild")
  if (backend == "cpp11") { skip_if_not_installed("cpp11"); skip_if_not_installed("decor") }
  if (backend == "rcpp") skip_if_not_installed("Rcpp")
  if (backend %in% c("extendr", "savvy")) {
    skip_if_not(identical(Sys.getenv("BN_TEST_RUST"), "true"), "set BN_TEST_RUST=true (needs cargo and network)")
    skip_if_not(nzchar(Sys.which("cargo")), "no cargo")
    skip_if_not_installed(if (backend == "extendr") "rextendr" else "savvy")
  }

  path <- local_fixture()
  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  res <- suppressMessages(capture.output(
    sc <- bn_scaffold(path, "running_mean", backend = backend)))

  # Files and wrapper are in place and the stub builds.
  expect_equal(sc$build, "ok")
  stub <- file.path(path, sc$stub)
  expect_true(file.exists(stub))
  rsrc <- readLines(file.path(path, "R", "numeric.R"))
  expect_true(any(grepl("^\\.running_mean_r <- function", rsrc)))
  expect_true(any(grepl("^running_mean <- function\\(x, k = 3L\\)", rsrc)))
  expect_false(any(grepl("bottleneck.disable", rsrc, fixed = TRUE)))
  expect_true(file.exists(file.path(path, ".bottleneck", "candidates", "running_mean",
                                    "orig", "numeric.R")))
  expect_match(desc_get(path, "Config/bottleneck/backend"), backend)

  # The stub fails verification with a readable reason.
  capture.output(v <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_equal(v$status, "fail")
  expect_match(v$failures[[1]]$actual, "not implemented")

  # Re-running is idempotent and never clobbers the stub.
  before <- readLines(file.path(path, "R", "numeric.R"))
  capture.output(sc2 <- bn_scaffold(path, "running_mean", backend = backend))
  expect_identical(readLines(file.path(path, "R", "numeric.R")), before)

  # A real implementation passes.
  writeLines(impls[[backend]]$code, stub)
  capture.output(bn_scaffold(path, "running_mean", backend = backend))
  capture.output(v <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_equal(v$status, "pass", info = paste(unlist(v$failures[[1]]), collapse = "\n"))
}

test_that("C scaffold builds, fails as a stub, and passes once implemented", {
  scaffold_roundtrip("c")
})
test_that("cpp11 scaffold builds, fails as a stub, and passes once implemented", {
  scaffold_roundtrip("cpp11")
})
test_that("Rcpp scaffold builds, fails as a stub, and passes once implemented", {
  scaffold_roundtrip("rcpp")
})

test_that("extendr scaffold builds, fails as a stub, and passes once implemented", {
  scaffold_roundtrip("extendr")
})

test_that("savvy scaffold builds, fails as a stub, and passes once implemented", {
  scaffold_roundtrip("savvy")
})

test_that("DESCRIPTION edits are surgical and idempotent", {
  path <- local_fixture()
  before <- readLines(file.path(path, "DESCRIPTION"))
  expect_true(desc_add(path, "LinkingTo", "cpp11"))
  expect_false(desc_add(path, "LinkingTo", "cpp11"))
  expect_true(desc_add(path, "Suggests", "withr"))
  after <- readLines(file.path(path, "DESCRIPTION"))
  expect_true(all(before[!grepl("^Suggests", before)] %in% after))
  expect_match(desc_get(path, "Suggests"), "testthat.*withr")
})

test_that("signature types map to backend types", {
  expect_equal(sig_kind(list(types = list("double"), classes = list("numeric"))), "double")
  expect_equal(sig_kind(list(types = list("integer", "double"),
                             classes = list("integer", "numeric"))), "mixed")
  expect_equal(sig_kind(list(types = list("integer"), classes = list("factor"))), "other")
  expect_equal(compiled_type("extendr", "character"), "Strings")
  expect_equal(compiled_type("savvy", "mixed"), "savvy::NumericSexp")
})

test_that("C scaffold follows a package's own registration instead of replacing it", {
  skip_on_cran()
  skip_if_not_installed("pkgbuild")
  skip_if_not(nzchar(Sys.which("gcc")) || nzchar(Sys.which("cc")), "no C compiler")
  path <- local_fixture()
  # A package that already has C code, its own init.c and a plain useDynLib().
  dir.create(file.path(path, "src"))
  writeLines(c("#include <R.h>", "#include <Rinternals.h>",
               "SEXP existing_double(SEXP x) { return Rf_ScalarReal(2 * Rf_asReal(x)); }"),
             file.path(path, "src", "existing.c"))
  writeLines(c("#include <R.h>", "#include <Rinternals.h>", "#include <R_ext/Rdynload.h>",
               "extern SEXP existing_double(SEXP);", "",
               "static const", "R_CallMethodDef callMethods[] = {",
               "  {\"existing_double\", (DL_FUNC) &existing_double, 1},",
               "  {NULL, NULL, 0}", "};", "",
               "void R_init_slowpkg(DllInfo *info) {",
               "  R_registerRoutines(info, NULL, callMethods, NULL, NULL);",
               "  R_useDynamicSymbols(info, FALSE);", "}"),
             file.path(path, "src", "init.c"))
  ns_before <- c(readLines(file.path(path, "NAMESPACE")), "useDynLib(slowpkg)")
  writeLines(ns_before, file.path(path, "NAMESPACE"))

  suppressMessages(bn_record(path, "running_mean", scale_factors = 2, max_elements = 2e4))
  capture.output(sc <- bn_scaffold(path, "running_mean", backend = "c"))

  expect_equal(sc$build, "ok")
  expect_identical(readLines(file.path(path, "NAMESPACE")), ns_before)   # untouched
  init <- readLines(file.path(path, "src", "init.c"))
  expect_true(any(grepl("existing_double", init)))                          # theirs kept
  expect_true(any(grepl("\"C_running_mean\"", init)))                       # ours added
  rsrc <- readLines(file.path(path, "R", "numeric.R"))
  expect_true(any(grepl(".Call(\"C_running_mean\", x, k, PACKAGE = \"slowpkg\")", rsrc, fixed = TRUE)))

  # Re-running doesn't register twice, and the stub is reachable from R.
  capture.output(bn_scaffold(path, "running_mean", backend = "c"))
  expect_equal(sum(grepl("\"C_running_mean\"", readLines(file.path(path, "src", "init.c")))), 1)
  capture.output(v <- bn_verify(path, "running_mean", fresh = FALSE))
  expect_match(v$failures[[1]]$actual, "not implemented")
})
