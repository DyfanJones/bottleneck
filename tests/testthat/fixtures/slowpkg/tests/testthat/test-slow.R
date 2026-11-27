test_that("count_words works", {
  lines <- rep(c("the quick brown fox", "jumps over  the lazy dog", "", "a"), 150)
  expect_equal(count_words(c("a b", "c")), c(2L, 1L))
  res <- count_words(lines)
  expect_length(res, 600)
  expect_true(is.na(count_words(NA_character_)))
})

test_that("running_mean works", {
  x <- sin(seq_len(20000) / 50)
  for (k in c(3L, 10L, 50L)) {
    r <- running_mean(x, k)
    expect_length(r, 20000)
  }
  expect_equal(running_mean(c(1, 2, 3), 2L), c(NA, 1.5, 2.5))
  expect_error(running_mean("a"))
})

test_that("log_summary prints", {
  expect_output(log_summary(1:10), "total")
})

test_that("network is mocked", {
  skip("no network in tests")
  fetch_json("https://example.com")
})
