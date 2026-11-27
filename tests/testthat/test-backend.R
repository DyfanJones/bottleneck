test_that("backend resolution follows argument > DESCRIPTION > detection > ask", {
  path <- local_fixture()
  expect_error(bn_backend(path), "won't pick a backend")
  expect_equal(bn_backend(path, "savvy"), list(backend = "savvy", source = "argument"))

  desc <- file.path(path, "DESCRIPTION")
  write("Config/bottleneck/backend: cpp11", desc, append = TRUE)
  expect_equal(bn_backend(path)$source, "DESCRIPTION")
  expect_equal(bn_backend(path, "c")$backend, "c")

  d <- read.dcf(desc)
  d <- d[, colnames(d) != "Config/bottleneck/backend", drop = FALSE]
  write.dcf(d, desc)
  dir.create(file.path(path, "src", "rust"), recursive = TRUE)
  writeLines('[dependencies]\nextendr-api = "*"', file.path(path, "src", "rust", "Cargo.toml"))
  expect_equal(bn_backend(path), list(backend = "extendr", source = "detected"))
})
