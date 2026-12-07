# Replay test: run each method day by day using only polls published by that day, and score it.
#
#   Rscript R/replay.R            # all datasets; writes outputs/replay_*.csv
#
# Datasets
# - ge2015, ge2017, ge2019, ge2024: Wikipedia polls before each election (testdata/), publication = fieldwork
#   end + 1 day; focus = the campaign.
# - live: the tracker's own polls from March 2025 (average inclusion rules), real upload dates.
#
# Scores
# 1. One-step-ahead error: for each poll from a pollster with at least 3 earlier polls, how far it lands from the
#    method's estimate the day before plus that pollster's usual offset. Lower = tracks opinion better without
#    chasing noise. Reported overall and for the window of interest.
# 2. Snapshot on key dates against a hindsight benchmark (centred 15-day mean of all polls by fieldwork date,
#    which uses future polls - what a smoother shows after the fact).
# 3. First day the momentum check flags each party in the window of interest.

source("R/common.R")
source("R/methods.R")

D <- as.Date
SETS <- list(
  ge2024 = list(start = D("2023-09-01"), end = D("2024-07-03"), focus = D(c("2024-05-22", "2024-07-03")),
                keys = D(c("2024-05-22", "2024-06-03", "2024-06-10", "2024-06-17", "2024-06-24", "2024-07-03")),
                label = "2024 campaign (22 May - 3 Jul 2024)"),
  ge2019 = list(start = D("2019-03-01"), end = D("2019-12-11"), focus = D(c("2019-10-30", "2019-12-11")),
                keys = D(c("2019-10-30", "2019-11-06", "2019-11-13", "2019-11-20", "2019-11-27", "2019-12-04", "2019-12-11")),
                label = "2019 campaign (30 Oct - 11 Dec 2019)"),
  ge2017 = list(start = D("2016-11-01"), end = D("2017-06-07"), focus = D(c("2017-04-18", "2017-06-07")),
                keys = D(c("2017-04-18", "2017-04-30", "2017-05-10", "2017-05-20", "2017-05-30", "2017-06-07")),
                label = "2017 campaign (18 Apr - 7 Jun 2017)"),
  ge2015 = list(start = D("2014-11-01"), end = D("2015-05-06"), focus = D(c("2015-03-30", "2015-05-06")),
                keys = D(c("2015-03-30", "2015-04-10", "2015-04-20", "2015-04-30", "2015-05-06")),
                label = "2015 campaign (30 Mar - 6 May 2015)"),
  live = list(start = D("2025-03-01"), end = NULL, focus = D(c("2026-06-15", "2026-09-15")),
              keys = D(c("2026-06-30", "2026-07-14", "2026-07-28", "2026-08-11", "2026-08-25", "2026-09-08")),
              label = "Burnham takeover (15 Jun - 15 Sep 2026)"))
KALMAN <- list(kalman_slow = list(q = 0.01), kalman_mid = list(q = 0.04), kalman_fast = list(q = 0.15),
               kalman_vfast = list(q = 0.5), kalman_adaptive = list(q = 0.02, adaptive = TRUE))

mean_of <- function(x) sum(x) / length(x)

# centred 15-day mean of every poll by fieldwork date (uses later polls: the after-the-fact benchmark)
hindsight <- function(polls, day, half = 7) {
  i <- which(abs(as.numeric(polls$end - day)) <= half)
  if (length(i) < 3) return(NULL)
  vapply(MAIN, function(k) mean_of(share_of(polls, k)[i]), 0)
}

test_sets <- function() {
  c(lapply(setNames(c(2015, 2017, 2019, 2024), paste0("ge", c(2015, 2017, 2019, 2024))),
           function(y) with_prev(load_testset(file.path(REPO, "testdata", sprintf("wiki_ge%d_polls.csv", y))))),
    list(live = with_prev(load_tracker())))
}

# For a level-only method: each poll's miss against the estimate the day before plus its pollster's offset
# (the mean of that pollster's last 6 misses)
predictive_errors <- function(polls, est_by_day, start, focus) {
  hist <- list(); errs <- lapply(setNames(MAIN, MAIN), function(k) list(all = numeric(0), focus = numeric(0)))
  for (j in seq_len(nrow(polls))) {
    e <- est_by_day[[iso(polls$published[j] - 1)]]
    if (is.null(e) || polls$published[j] < start) next
    f <- polls$firm[j]
    if (is.null(hist[[f]])) hist[[f]] <- lapply(setNames(MAIN, MAIN), function(k) numeric(0))
    for (k in MAIN) {
      raw <- share_of(polls, k)[j] - e[[k]]
      h <- hist[[f]][[k]]
      if (length(h) >= 3) {
        err <- raw - mean_of(tail(h, 6))
        errs[[k]]$all <- c(errs[[k]]$all, abs(err))
        if (polls$published[j] >= focus[1] && polls$published[j] <= focus[2]) errs[[k]]$focus <- c(errs[[k]]$focus, abs(err))
      }
      hist[[f]][[k]] <- c(h, raw)
    }
  }
  errs
}

# Run the forward-only filter for each party; each poll's pre-update miss (house effect included) is its error
kalman_errors <- function(polls, start, end, focus, kw) {
  errs <- list(); series <- list()
  for (k in MAIN) {
    r <- kalman_forward(polls, start, end, k, q = kw$q, adaptive = isTRUE(kw$adaptive))
    ok <- r$resid$n_prior >= 3 & r$resid$date >= start
    errs[[k]] <- list(all = abs(r$resid$resid[ok]),
                      focus = abs(r$resid$resid[ok & r$resid$date >= focus[1] & r$resid$date <= focus[2]]))
    series[[k]] <- r$level
  }
  days <- names(series[[1]])
  list(errs = errs, series = setNames(lapply(days, function(d) vapply(MAIN, function(k) series[[k]][[d]], 0)), days))
}

run_set <- function(name, polls) {
  cfg <- SETS[[name]]
  start <- cfg$start
  end <- if (is.null(cfg$end)) max(polls$published) else cfg$end
  focus <- cfg$focus
  cat(sprintf("\n=== %s: %d polls, %d firms; focus %s\n", name, nrow(polls), length(unique(polls$firm)), cfg$label))
  results <- list(); series <- list()
  wdays <- seq(start - 60, end, by = "day")
  w <- setNames(lapply(wdays, function(d) window_average(polls, d)), iso(wdays))
  results[["window_avg (v0.1)"]] <- predictive_errors(polls, w, start, focus)
  series[["window_avg (v0.1)"]] <- Filter(Negate(is.null), w[iso(wdays[wdays >= start])])
  for (label in names(KALMAN)) {
    e <- kalman_errors(polls, start, end, focus, KALMAN[[label]])
    results[[label]] <- e$errs; series[[label]] <- e$series
  }
  # 1. predictive error table
  cat("\nMean absolute error predicting each firm's next poll (points), all parties averaged:\n")
  cat(sprintf("  %-22s %13s %13s   per party (focus): %s\n", "method", "whole period", "focus window",
              paste(sprintf("%5s", MAIN), collapse = " ")))
  rows <- list()
  for (m in names(results)) {
    e <- results[[m]]
    allm <- mean_of(vapply(MAIN, function(k) mean_of(e[[k]]$all), 0))
    fk <- Filter(function(k) length(e[[k]]$focus) > 0, MAIN)
    foc <- mean_of(vapply(fk, function(k) mean_of(e[[k]]$focus), 0))
    per <- vapply(MAIN, function(k) mean_of(e[[k]]$focus), 0)
    cat(sprintf("  %-22s %13.2f %13.2f   %s%s\n", m, allm, foc, strrep(" ", 20), paste(sprintf("%5.2f", per), collapse = " ")))
    rows[[length(rows) + 1]] <- c(list(dataset = name, method = m, mae_all = pyround(allm, 3), mae_focus = pyround(foc, 3)),
                                  setNames(as.list(pyround(per, 3)), paste0("mae_focus_", MAIN)),
                                  list(n_focus = length(e$LAB$focus)))
  }
  # 2. snapshots
  cat("\nLabour / populist right (UKIP, Brexit Party, Reform) on key dates, as known that day, v hindsight:\n")
  cat(sprintf("  %-10s %s %17s\n", "date", paste(sprintf("%17s", substr(names(series), 1, 16)), collapse = " "), "hindsight"))
  snaps <- list()
  for (d in as.list(cfg$keys)) {
    if (d > end) next
    hs <- hindsight(polls, d)
    cells <- character(0)
    for (m in names(series)) {
      v <- series[[m]][[iso(d)]]
      cells <- c(cells, if (!is.null(v)) sprintf("%5.1f / %5.1f", v[["LAB"]], v[["REF"]]) else sprintf("%13s", "-"))
      if (!is.null(v)) snaps[[length(snaps) + 1]] <- c(list(dataset = name, date = iso(d), method = m), as.list(pyround(v, 2)))
    }
    if (!is.null(hs)) snaps[[length(snaps) + 1]] <- c(list(dataset = name, date = iso(d), method = "hindsight"), as.list(pyround(hs, 2)))
    if (!is.null(hs)) cat(sprintf("  %-10s %s %7.1f / %5.1f\n", iso(d), paste(sprintf("%17s", cells), collapse = " "), hs[["LAB"]], hs[["REF"]]))
    else cat("\n")
  }
  # 3. momentum flags in the focus window
  cat("\nMomentum check in the focus window (first flag, then days flagged):\n")
  flags <- list()
  for (d in as.list(seq(focus[1], min(focus[2], end), by = "day"))) {
    m <- momentum(polls, d)
    for (k in MAIN) if (m[[k]]$flag) {
      flags[[length(flags) + 1]] <- list(dataset = name, date = iso(d), party = k,
                                         direction = if (m[[k]]$mean_change > 0) "up" else "down",
                                         up = m[[k]]$up, down = m[[k]]$down, n_polls = m[[k]]$n_polls,
                                         mean_change = pyround(m[[k]]$mean_change, 2), p = pyround(m[[k]]$p, 4))
    }
  }
  for (k in MAIN) {
    fk <- Filter(function(f) f$party == k, flags)
    if (length(fk)) {
      f0 <- fk[[1]]
      cat(sprintf("  %-4s first %s (%s: %d of %d polls, mean %+.1f, p=%.3f); flagged on %d days\n", k, f0$date, f0$direction,
                  if (f0$direction == "down") f0$down else f0$up, f0$n_polls, f0$mean_change, f0$p, length(fk)))
    } else cat(sprintf("  %-4s never flagged\n", k))
  }
  # daily series for charts
  daily <- list()
  for (m in names(series)) {
    s <- series[[m]]
    for (d in sort(names(s), method = "radix")) daily[[length(daily) + 1]] <- c(list(dataset = name, method = m, date = d), as.list(pyround(s[[d]], 2)))
  }
  for (d in as.list(seq(start, end, by = "day"))) {
    hs <- hindsight(polls, d)
    if (!is.null(hs)) daily[[length(daily) + 1]] <- c(list(dataset = name, method = "hindsight", date = iso(d)), as.list(pyround(hs, 2)))
  }
  list(rows, snaps, flags, daily)
}

write_rows <- function(name, rows) if (length(rows)) write_pycsv(rbindlist(rows, fill = TRUE), outp(name))

main <- function() {
  out <- list(replay_scores.csv = list(), replay_snapshots.csv = list(), replay_momentum_flags.csv = list(), replay_daily.csv = list())
  sets <- test_sets()
  for (name in names(sets)) {
    r <- run_set(name, sets[[name]])
    for (i in seq_along(out)) out[[i]] <- c(out[[i]], r[[i]])
  }
  for (f in names(out)) write_rows(f, out[[f]])
}

if (sys.nframe() == 0) main()
