local_fixture <- function(env = parent.frame()) {
  dir <- tempfile("bn-")
  dir.create(dir)
  file.copy(test_path("fixtures", "slowpkg"), dir, recursive = TRUE)
  path <- file.path(dir, "slowpkg")
  withr::defer({
    try(pkgload::unload("slowpkg"), silent = TRUE)
    unlink(dir, recursive = TRUE)
  }, envir = env)
  path
}
