# Which candidates are worth porting --------------------------------------------
#
# A candidate's share of the workload caps what porting it can gain end to end
# (Amdahl's law: if it took no time at all the workload would run
# 1 / (1 - share) times faster). The rule below works down the list by share,
# skips what can't or shouldn't be ported, and removes time that is already
# counted in a candidate that was selected earlier (a caller contains its
# callees' time).

port_share <- 0.05      # at least this share of the workload: recommended
consider_share <- 0.02  # between this and port_share: worth a look
callback_min_own <- 0.5 # a function that calls user code needs at least this much of its own
# A caller whose time is at least this fraction inside one callee is a thin wrapper.
thin_wrapper_fraction <- 0.9
ceiling_cap <- 0.99     # keeps 1 / (1 - share) finite

# Fraction of `callee`'s time that is spent inside calls made directly by
# `caller`. Uses the inclusive time recorded per caller -> callee edge; falls
# back to the share of calls when no edge times are available.
call_fraction <- function(edges, caller, callee, callee_calls, callee_time_s = NA) {
  if (is.null(edges) || !nrow(edges)) return(0)
  pair <- edges$caller == caller & edges$callee == callee
  if (!any(pair)) return(0)
  if ("time_s" %in% names(edges) && isTRUE(callee_time_s > 0)) {
    return(min(1, sum(edges$time_s[pair]) / callee_time_s))
  }
  if (!isTRUE(callee_calls > 0)) return(0)
  min(1, sum(edges$n[pair]) / callee_calls)
}

# Adds `adjusted_share`, `ceiling`, `recommendation` and `reason` to each
# candidate, and returns the candidates with the combined ceiling.
add_recommendations <- function(cands, edges) {
  if (!length(cands)) return(list(candidates = cands, ceiling = 1, selected = character(), overlap_suspected = FALSE))
  fns <- vapply(cands, `[[`, "", "fn")
  shares <- vapply(cands, function(c) c$share %||% 0, 0)
  calls <- vapply(cands, function(c) c$calls %||% 0, 0)
  ctime <- vapply(cands, function(c) (c$time_counted_ms %||% NA_real_) / 1000, 0)
  names(shares) <- names(calls) <- names(ctime) <- fns

  eligible_reason <- function(c) {
    if (c$portability <= 0) {
      cats <- unique(vapply(c$blockers, function(b) b$category, ""))
      why <- vapply(Filter(function(b) identical(b$category, "data_type"), c$blockers), `[[`, "", "reason")
      return(paste0("not portable: ", paste(cats, collapse = ", "),
                    if (length(why)) paste0(" (", why[1], ")")))
    }
    if (c$status %in% c("verified", "merged", "in_progress")) {
      return(NULL)  # handled as "done" below
    }
    if (identical(c$status, "abandoned")) return("abandoned earlier")
    counted <- isTRUE(c$indirect) && isTRUE(c$time_counted_ms >= 30)
    if ((c$samples %||% 0) < noise_samples && !counted) {
      return(sprintf("only %d profiler sample(s): its time is noise", c$samples %||% 0))
    }
    NULL
  }

  rec <- rep("skip", length(cands)); reason <- rep("", length(cands))
  adjusted <- shares
  reducible <- rep(0, length(cands)); reducible_low <- rep(0, length(cands))
  blocked <- rep(FALSE, length(cands))
  selected <- character()
  # A function that only hands its work to one candidate (a thin wrapper) is
  # considered after it, so the port is the function where the time is, not
  # the wrapper around it.
  key <- shares
  if (!is.null(edges) && nrow(edges)) {
    for (pass in seq_along(fns)) {
      changed <- FALSE
      for (i in seq_along(fns)) {
        if (!isTRUE(ctime[[i]] > 0)) next
        e <- edges[edges$caller == fns[i] & edges$callee %in% setdiff(fns, fns[i]), , drop = FALSE]
        if (!nrow(e) || !"time_s" %in% names(e)) next
        j <- which.max(e$time_s)
        if (e$time_s[j] / ctime[[i]] >= thin_wrapper_fraction) {
          d <- match(e$callee[j], fns)
          if (key[[i]] >= key[[d]]) { key[[i]] <- key[[d]] - 1e-6; changed <- TRUE }
        }
      }
      if (!changed) break
    }
  }
  for (i in order(-key)) {
    c <- cands[[i]]
    if (c$status %in% c("verified", "merged", "in_progress")) {
      rec[i] <- "done"; reason[i] <- paste0("already ported (", c$status, ")"); next
    }
    why <- eligible_reason(c)
    if (!is.null(why)) { reason[i] <- why; adjusted[i] <- 0; blocked[i] <- TRUE; next }

    adj <- shares[i]
    best_absorbed <- 0; absorber <- NULL
    for (s in selected) {
      # time of a selected callee that this candidate already contains
      adj <- adj - shares[[s]] * call_fraction(edges, c$fn, s, calls[[s]], ctime[[s]])
      # calls from a selected caller are absorbed by that caller's port
      absorbed <- shares[i] * call_fraction(edges, s, c$fn, calls[i], ctime[[i]])
      adj <- adj - absorbed
      if (absorbed > best_absorbed) { best_absorbed <- absorbed; absorber <- s }
    }
    adj <- max(0, adj)
    adjusted[i] <- adj
    # Time in a user-supplied function stays in R whatever we do; time inside
    # base R functions may or may not (tiny calls made many times vanish into
    # a port, heavy ones stay). So: a function that calls user code is judged on
    # the part that is its own or base code, and every candidate gets a range.
    own <- c$own_fraction %||% NA_real_
    base <- c$base_fraction %||% NA_real_
    has_cb <- any(vapply(c$blockers, function(b) identical(b$category, "callback"), logical(1)))
    # base R time only counts as removable when it is made of small calls
    small <- c$base_small_fraction %||% NA_real_
    base_eff <- if (!is.na(small)) small else base
    reach <- if (is.na(own)) 1 else min(1, own + (if (is.na(base_eff)) 0 else base_eff))
    maybe <- c$base_maybe_fraction %||% 0
    if (has_cb && !is.na(own) && reach + maybe < callback_min_own) {
      # say where the rest is: in the user's function, or in heavy base R calls
      theirs <- max(0, 1 - own - (if (is.na(base)) 0 else base))
      heavy <- max(0, (if (is.na(base)) 0 else base) - (if (is.na(base_eff)) 0 else base_eff) - maybe)
      reason[i] <- sprintf("only %.0f%% of its time is its own code or short base calls; %s", 100 * reach,
                           if (heavy > theirs) sprintf("%.0f%% is in long or uncounted base R calls", 100 * heavy)
                           else "the rest is the user-supplied function it calls")
      blocked[i] <- TRUE
      next
    }
    if (has_cb && is.na(own)) {
      reason[i] <- "calls a user-supplied function and there are too few samples to tell how much of its time is its own code"
      blocked[i] <- TRUE
      next
    }
    # optimistic: what a port could remove. Known heavy base R calls (eigen,
    # a big sort) stay, so a function made only of those has nothing to gain.
    native <- c$compiled_fraction %||% 0
    g <- adj * (if (has_cb || !is.na(small)) reach else 1 - native)
    low <- adj * (if (is.na(own)) 0 else own)                   # own code only
    # with the base calls that may or may not be overhead
    g_high <- if (maybe > 0) adj * min(1, reach + maybe) else g
    reducible[i] <- g_high; reducible_low[i] <- low
    base_note <- if (!is.na(base) && base >= 0.3 && !is.na(small)) {
      top <- c$base_top
      det <- if (length(top)) paste0(vapply(utils::head(Filter(function(t) isTRUE(t$calls > 0), top), 2), function(t)
        sprintf("%s: %s calls%s", t$fn, format(t$calls, big.mark = ",", scientific = FALSE),
                if (is.null(t$mean_us)) "" else sprintf(", about %.0f us each", t$mean_us)), ""),
        collapse = "; ") else ""
      sprintf(" (%.0f%% of its time is inside base R functions, %.0f%% of it small calls a port removes%s)",
              100 * base, 100 * small, if (nzchar(det)) paste0(" - ", det) else "")
    } else if (!is.na(base) && base >= 0.6) {
      sprintf(" (%.0f%% of its time is inside base R functions: the gain depends on whether those calls are small and many, which a port removes, or large, which it does not)", 100 * base)
    } else ""
    if (native >= 0.3) {
      base_note <- paste0(base_note, sprintf(" (%.0f%% of its time is already in compiled code)", 100 * native))
    }
    if (g >= port_share) {
      rec[i] <- "port"; reason[i] <- sprintf("%.0f%% of the workload%s", 100 * g, base_note)
      selected <- c(selected, c$fn)
    } else if (g >= consider_share) {
      rec[i] <- "consider"; reason[i] <- sprintf("%.1f%% of the workload: modest gain%s", 100 * g, base_note)
    } else if (g_high >= consider_share) {
      rec[i] <- "consider"
      reason[i] <- sprintf(paste0("up to %.0f%% of the workload: %.0f%% of its time is in base R calls of %.0f us to %.0f ms, ",
                                  "which a port removes only if it does that work much faster"),
                           100 * g_high, 100 * maybe, small_call_us, maybe_call_us / 1000)
    } else {
      reason[i] <- if (adj < shares[i] * 0.5 && shares[i] >= 0.01) {
        if (!is.null(absorber)) sprintf("most of its time is inside `%s`, which is recommended: porting that one includes this (they are ported together)", absorber)
        else "most of its time is already counted in a selected candidate"
      } else {
        sprintf("a port would remove %.1f%% of the workload, too little to matter", 100 * g)
      }
    }
  }
  for (i in seq_along(cands)) {
    cands[[i]]$adjusted_share <- round(adjusted[[i]], 4)
    cands[[i]]$removable_share <- round(reducible[[i]], 4)
    cands[[i]]$ceiling_low <- if (blocked[i]) NULL else round(1 / (1 - min(ceiling_cap, reducible_low[[i]])), 2)
    # blocked and noisy rows have no meaningful ceiling
    cands[[i]]$ceiling <- if (blocked[i]) NULL else round(1 / (1 - min(ceiling_cap, reducible[[i]])), 2)
    cands[[i]]$recommendation <- rec[i]
    cands[[i]]$reason <- reason[i]
    cands[[i]]$rank <- i
  }
  total <- sum(reducible[rec == "port"])
  # Selected candidates can still overlap in ways the edge times don't show
  # (indirect calls). A total this large is not believable: say so instead.
  implausible <- total > 0.9 && sum(rec == "port") > 1L
  list(candidates = cands,
       ceiling = if (implausible) NA_real_ else round(1 / (1 - min(ceiling_cap, total)), 2),
       selected = selected, overlap_suspected = implausible)
}

# Why nothing is recommended, from what the scan measured. A better workload is
# only suggested when this one is too thin to judge.
nothing_to_port <- function(result) {
  cands <- result$candidates
  pct <- function(x) sprintf("%.0f%%", 100 * x)
  native <- result$compiled_time_share %||% 0
  blocked <- Filter(function(c) (c$portability %||% 0) <= 0, cands)
  portable <- Filter(function(c) (c$portability %||% 0) > 0 && !identical(c$recommendation, "done"), cands)
  largest <- function(set) set[[which.max(vapply(set, function(c) c$share %||% 0, 0))]]
  out <- "Nothing qualifies for porting."
  if (native >= 0.2) {
    out <- c(out, sprintf("- %s of the run is inside compiled code the package already calls: porting R cannot speed that up. To make it faster, look at that source.",
                          pct(native)))
  }
  if (length(blocked)) {
    b <- largest(blocked)
    out <- c(out, sprintf("- %d hot function(s) can't be ported; the largest is `%s` (%s of the run, %s).",
                          length(blocked), b$fn, pct(b$share), b$reason %||% "blocked"))
  }
  if (length(portable)) {
    p <- largest(portable)
    out <- c(out, sprintf("- The largest function that could be ported is `%s`: %.1f%% of the run (%s).",
                          p$fn, 100 * p$share, p$reason %||% "not recommended"))
  }
  thin <- isTRUE(result$provisional)
  c(out, "", if (thin) paste("The workload is too small to be sure (see warnings). Write one that calls the package the way people",
                             "really use it, in `.bottleneck/workload.R` (`bn_workload()` writes a starting point), and scan again.")
    else "The workload was large enough to judge. If it is not how the package is really used, change `.bottleneck/workload.R` and scan again.")
}

# A short, readable summary for the coding agent (and for people).
write_scan_md <- function(path, result) {
  cands <- result$candidates
  lines <- c(
    sprintf("# bottleneck scan: %s", result$package), "",
    sprintf("Workload `%s`: %.2fs, %d profiler samples (%d in package code), %s.",
            result$workload, result$total_time_s, result$profiler_samples %||% 0L,
            result$profiler_samples_in_package %||% 0L, result$created),
    "")
  if (length(result$warnings)) {
    lines <- c(lines, "## Warnings", "", paste0("- ", unlist(result$warnings)), "")
  }
  if (!length(cands)) {
    lines <- c(lines, "## Recommendation", "", nothing_to_port(result), "")
  }
  if (length(cands)) {
    rows <- vapply(cands, function(c) {
      pct <- function(x) if (is.null(x)) "-" else sprintf("%.0f%%", 100 * x)
      sprintf("| %d | `%s` | %s | %.1f%% | %s | %s | %s | %.2f | %s | %s | %s |", c$rank, c$fn,
              fmt_time(c$total_time_ms / 1000), 100 * c$share, pct(c$own_fraction), if (is.null(c$base_small_fraction) || is.null(c$base_fraction)) pct(c$base_fraction) else sprintf("%s (%s small)", pct(c$base_fraction), pct(c$base_small_fraction)),
              c$samples, c$portability,
              if (is.null(c$ceiling)) "-" else sprintf("%.2f-%.2fx", c$ceiling_low %||% c$ceiling, c$ceiling),
              c$recommendation, c$reason)
    }, "")
    lines <- c(lines, "## Candidates", "",
      "| rank | function | time | share | own code | base R | samples | portability | ceiling | recommendation | why |",
      "|---|---|---|---|---|---|---|---|---|---|---|", rows, "",
      "Shares are inclusive, so a caller and its callees overlap and the column can add up to more than 100%.", "")
    sel <- result$recommended
    lines <- c(lines, "## Recommendation", "",
      if (length(sel)) c(
        if (isTRUE(result$provisional)) "**Provisional:** the workload is too small (see warnings) for this ranking to be trusted. Treat it as a hint and write a realistic workload before porting.",
        if (isTRUE(result$provisional)) "",
        sprintf("Port, in this order: %s.", paste0("`", sel, "`", collapse = ", ")),
        if (is.null(result$ceiling_if_recommended) || is.na(result$ceiling_if_recommended))
          "Their combined share is implausibly large (over 90% of the workload), so they probably overlap in ways the scan can't see. Port the first one and re-scan."
        else sprintf("Together they cover about %.0f%% of the workload, so the most they can give end to end is about **%.1fx**, however fast the compiled code is.",
                100 * (1 - 1 / result$ceiling_if_recommended), result$ceiling_if_recommended),
        "", "Port one at a time and check it with `bn_verify()` and `bn_bench()` before the next.")
      else nothing_to_port(result),
      "")
  }
  if (length(result$compiled)) {
    lines <- c(lines, "## Already compiled", "",
      "These only call compiled code, so there is nothing to port. Compiled is not the same as fast: if one matters, look at its source.", "",
      "| function | time | share | calls |", "|---|---|---|---|",
      vapply(result$compiled, function(c) sprintf("| `%s` | %s | %.1f%% | %.0f |", c$fn,
        fmt_time(c$total_time_ms / 1000), 100 * c$share, c$calls), ""), "")
  }
  lines <- c(lines, coverage_lines(result$coverage))
  lines <- c(lines, "## How these numbers are calculated", "",
    sprintf("- **time**: the larger of two measurements of the function's inclusive time. The *profiler* time is `samples x interval` from `Rprof` (unbiased, but it misses very fast functions called many times). The *counting* time comes from a second run with a hook in every package function, minus the hook's own cost (about %.0f us per call, calibrated). `time_source` in `scan.json` says which one a row used; both are stored.",
            result$hook_overhead_us %||% 0),
    "- **share**: time divided by the workload's wall time, not counting the loading and byte-compiling of code in the first run. Shares of a caller and its callee overlap.",
    "- **samples**: profiler samples that had the function on the stack. Under 3, a row is noise.",
    "- **own code / base R**: of the profiler samples that had the function on the stack, the fraction whose innermost frame was package code, or a base/stats/utils function. The remainder is user callbacks and other packages, which stay in R. Package code is what a port removes. Base R time is ambiguous: heavy work (`sort` of a million values) stays, but tiny calls made many times (a 4x4 `solve`, `stopifnot()` per call) disappear into the port. The counting pass counts the calls to those base functions, and a call that averages under 50 us is called *small*; the `small` figure is the part of the base time a port should remove. Looping in `apply()`, `lapply()` and the like, and the function they apply, counts as removable however long the call is (not the applied function when it is the user's). Calls of 50 us to 1 ms can raise a row to `consider`, never to `port`. `-` means too few samples to tell.",
    "- **ceiling**: a range, `1 / (1 - share)` for the function's share *after* removing time already counted in a candidate selected earlier. The upper end assumes the base R time can be absorbed, the lower end counts only its own code. Both assume the compiled code takes no time; a real port gets less. For a function that calls user code, the share is first scaled by the own plus base fraction. `-` means blocked or noisy.",
    sprintf("- **recommendation**: `port` when the removable share is at least %.0f%%, `consider` from %.0f%%; blocked, noisy and already-ported functions are skipped. A function that calls a user-supplied function needs at least %.0f%% own code.",
            100 * port_share, 100 * consider_share, 100 * callback_min_own),
    "", "Full detail, including the caller to callee call counts: `.bottleneck/scan.json`.")
  writeLines(lines, bn_dir(path, "SCAN.md"))
  invisible()
}

# Keep a timestamped copy of each scan so earlier numbers stay checkable.
save_scan_history <- function(path, keep = 10L) {
  src <- bn_dir(path, "scan.json")
  hist <- bn_dir(path, "history")
  bn_ensure_dir(hist)
  file.copy(src, file.path(hist, paste0("scan-", format(Sys.time(), "%Y%m%d-%H%M%S"), ".json")))
  old <- sort(list.files(hist, pattern = "^scan-.*\\.json$", full.names = TRUE), decreasing = TRUE)
  if (length(old) > keep) unlink(old[-seq_len(keep)])
  invisible()
}
