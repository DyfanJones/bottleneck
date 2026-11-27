init_hashes <- function(path) {
  fs <- list.files(path, recursive = TRUE, all.files = TRUE)
  fs <- fs[!grepl("^\\.bottleneck/", fs)]
  stats::setNames(unname(tools::md5sum(file.path(path, fs))), fs)
}

test_that("bn_init installs the skill and the AGENTS.md block, and is idempotent", {
  path <- local_fixture()
  suppressMessages(bn_init(path))
  skill <- file.path(path, ".claude", "skills", "bottleneck", "SKILL.md")
  expect_true(file.exists(skill))
  expect_identical(readLines(skill, n = 1), "---")
  expect_true(any(grepl("bottleneck-version", readLines(skill))))
  agents <- readLines(file.path(path, "AGENTS.md"))
  expect_true(all(c("<!-- bottleneck:start -->", "<!-- bottleneck:end -->") %in% agents))
  ign <- readLines(file.path(path, ".Rbuildignore"))
  expect_true(all(c("^\\.bottleneck$", "^\\.claude$", "^AGENTS\\.md$") %in% ign))

  before <- init_hashes(path)
  expect_length(suppressMessages(bn_init(path)), 0)
  expect_identical(init_hashes(path), before)
})

test_that("bn_init keeps the user's own content", {
  path <- local_fixture()
  writeLines(c("# My rules", "be nice"), file.path(path, "AGENTS.md"))
  skill <- file.path(path, ".claude", "skills", "bottleneck", "SKILL.md")
  dir.create(dirname(skill), recursive = TRUE)
  writeLines("mine", skill)
  suppressMessages(bn_init(path))
  expect_identical(readLines(skill), "mine")            # unmanaged file untouched
  agents <- readLines(file.path(path, "AGENTS.md"))
  expect_identical(agents[1:2], c("# My rules", "be nice"))
  # a stale block is replaced in place, text after it survives
  s <- which(agents == "<!-- bottleneck:start -->")
  stale <- c(agents[seq_len(s - 1)], "<!-- bottleneck:start -->", "old", "<!-- bottleneck:end -->", "tail")
  writeLines(stale, file.path(path, "AGENTS.md"))
  suppressMessages(bn_init(path))
  now <- readLines(file.path(path, "AGENTS.md"))
  expect_false("old" %in% now)
  expect_identical(now[length(now)], "tail")
  expect_identical(sum(now == "<!-- bottleneck:start -->"), 1L)
})

test_that("agents = character() installs nothing", {
  path <- local_fixture()
  suppressMessages(bn_init(path, agents = character()))
  expect_false(file.exists(file.path(path, "AGENTS.md")))
  expect_false(dir.exists(file.path(path, ".claude")))
})

test_that("bn_scan installs the agent files once", {
  path <- local_fixture()
  suppressMessages(utils::capture.output(bn_scan(path)))
  expect_true(file.exists(file.path(path, ".claude", "skills", "bottleneck", "SKILL.md")))
  unlink(file.path(path, "AGENTS.md"))
  suppressMessages(utils::capture.output(bn_scan(path)))
  expect_false(file.exists(file.path(path, "AGENTS.md")))  # not re-added after the user removed it
})
