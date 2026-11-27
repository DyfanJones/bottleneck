test_that("every example in the corpus is complete and its examples parse", {
  root <- testthat::test_path("..", "..", "examples")
  skip_if_not(dir.exists(root), "examples/ is not part of the installed package")
  known <- c(sieve = "sieve", editdist = "edit_distance", bilinear = "bilinear", rolling = "rolling_sd")
  for (nm in names(known)) {
    pkg <- file.path(root, nm, "pkg")
    expect_true(all(file.exists(file.path(pkg, c("DESCRIPTION", "NAMESPACE")))), info = nm)
    ref <- file.path(root, nm, "reference", paste0(known[[nm]], ".c"))
    expect_true(file.exists(ref), info = nm)
    expect_match(paste(readLines(ref), collapse = "\n"), paste0("SEXP C_", known[[nm]], "\\("), info = nm)
    for (rd in list.files(file.path(pkg, "man"), full.names = TRUE)) {
      ex <- tempfile(fileext = ".R")
      tools::Rd2ex(rd, ex)
      expect_no_error(parse(ex))
    }
    # the package itself loads and the known function exists
    ns <- suppressMessages(pkgload::load_all(pkg, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
    expect_true(is.function(ns$env[[known[[nm]]]]), info = nm)
  }
})
