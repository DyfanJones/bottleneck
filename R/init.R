#' Set a package up so a coding agent knows how to use bottleneck
#'
#' Installs the instructions a coding agent needs to find and use bottleneck,
#' and makes sure `.bottleneck/` and the agent files are excluded from the
#' built package. It writes:
#'
#' * `.claude/skills/bottleneck/SKILL.md`, the skill Claude Code loads on
#'   demand (when `"claude"` is in `agents`);
#' * a marked block in `AGENTS.md`, which most other coding agents read (when
#'   `"agents"` is in `agents`). Only the block between the
#'   `<!-- bottleneck:start -->` and `<!-- bottleneck:end -->` markers is ever
#'   replaced; the rest of the file is left alone.
#'
#' It is safe to re-run, which is also how to refresh the files after updating
#' bottleneck. A skill file that does not carry bottleneck's version marker
#' is yours and is never overwritten. [bn_scan()] calls this for you the first
#' time it runs in a package, so calling it directly is optional.
#'
#' @param path Path to the package source.
#' @param agents Which agent files to install: any of `"claude"` and
#'   `"agents"`. Use `character()` to install none.
#' @return The files written (relative to `path`), invisibly.
#' @export
bn_init <- function(path = ".", agents = c("claude", "agents")) {
  path <- normalizePath(path, mustWork = TRUE)
  agents <- intersect(agents, c("claude", "agents"))
  bn_ensure_dir(bn_dir(path))
  written <- character()
  if ("claude" %in% agents) written <- c(written, install_claude_skill(path))
  if ("agents" %in% agents) written <- c(written, install_agents_block(path))
  ensure_buildignore(path, c(
    if ("claude" %in% agents) "^\\.claude$",
    if ("agents" %in% agents) "^AGENTS\\.md$"))
  if (length(written)) {
    msg("agent instructions written: %s", paste(written, collapse = ", "))
  } else {
    msg("agent instructions already up to date")
  }
  msg("next: ask your coding agent to speed up the package, or run bn_scan()")
  invisible(written)
}

# Called by bn_scan(): installs the agent files once, never on later runs, so a
# user who deleted or edited them is not overridden.
ensure_init <- function(path) {
  if (file.exists(bn_dir(path, "init.json"))) return(invisible())
  tryCatch(bn_init(path), error = function(e) msg("could not install agent files: %s", conditionMessage(e)))
  write_json(list(version = as.character(utils::packageVersion("bottleneck"))), bn_dir(path, "init.json"))
  invisible()
}

version_marker <- function() {
  sprintf("<!-- bottleneck-version: %s -->", utils::packageVersion("bottleneck"))
}

marker_pattern <- "<!-- bottleneck-version: ([^ ]+) -->"

install_claude_skill <- function(path) {
  src <- system.file("skill", "SKILL.md", package = "bottleneck")
  if (!nzchar(src)) stop("bottleneck's SKILL.md is missing from the installation", call. = FALSE)
  lines <- readLines(src, warn = FALSE)
  # The marker goes right after the closing front-matter fence.
  fences <- which(lines == "---")
  at <- if (length(fences) >= 2) fences[2] else 0
  lines <- append(lines, version_marker(), after = at)

  rel <- file.path(".claude", "skills", "bottleneck", "SKILL.md")
  dest <- file.path(path, rel)
  if (file.exists(dest)) {
    cur <- readLines(dest, warn = FALSE)
    if (!any(grepl(marker_pattern, cur))) {
      msg("%s exists and is not managed by bottleneck; left alone", rel)
      return(character())
    }
    if (identical(cur, lines)) return(character())
  }
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  write_lines(lines, dest)
  rel
}

agents_block <- function() {
  c("<!-- bottleneck:start -->",
    version_marker(),
    "## Speeding up this package with bottleneck",
    "",
    "The `bottleneck` R package finds slow R functions here and helps port them",
    "to compiled code, checking each port against recorded calls of the original.",
    "Use it when asked to speed up, profile or port this package. Run every",
    "command from the package root, each in a fresh `Rscript` process.",
    "",
    "1. `Rscript -e 'bottleneck::bn_scan(\".\")'`, then read `.bottleneck/SCAN.md`.",
    "   Confirm with the user before porting more than one function.",
    "2. `Rscript -e 'bottleneck::bn_port(\".\", \"<fn>\")'` scaffolds the port. Then read",
    "   `.bottleneck/CONTEXT.md` and `.bottleneck/candidates/<fn>/TASK.md`.",
    "   If it cannot pick a backend, ask the user; never choose silently.",
    "3. Implement the stub named in TASK.md, then `bottleneck::bn_verify(\".\", \"<fn>\")`",
    "   and read `verify.json` until it passes. Do not weaken the comparison",
    "   or edit recordings.",
    "4. `bottleneck::bn_bench(\".\", \"<fn>\")`. If the port is not faster, mark it",
    "   with `bn_status(\".\", \"<fn>\", \"abandoned\", reason = \"...\")`.",
    "5. `bottleneck::bn_verdict(\".\")` and `bottleneck::bn_report(\".\")`. To drop a",
    "   port, use `bottleneck::bn_unport(\".\", \"<fn>\")`.",
    "<!-- bottleneck:end -->")
}

install_agents_block <- function(path) {
  rel <- "AGENTS.md"
  dest <- file.path(path, rel)
  block <- agents_block()
  cur <- if (file.exists(dest)) readLines(dest, warn = FALSE) else character()
  s <- which(cur == "<!-- bottleneck:start -->")
  e <- which(cur == "<!-- bottleneck:end -->")
  e <- e[e > (s[1] %||% Inf)]
  new <- if (length(s) && length(e)) {
    c(cur[seq_len(s[1] - 1)], block, cur[seq_len(length(cur) - e[1]) + e[1]])
  } else {
    c(cur, if (length(cur) && nzchar(cur[length(cur)])) "", block)
  }
  if (identical(new, cur)) return(character())
  write_lines(new, dest)
  rel
}
