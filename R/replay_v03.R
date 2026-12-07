# Replay test for v0.3: can the average be steadier without losing the early warning?
#
#   Rscript R/replay_v03.R     # writes outputs/replay_v03_scores.csv, replay_v03_flags.csv
#
# Variants (all forward-only for the live estimate):
#   fast         v0.2: Kalman, q = 0.15
#   fast+noise   v0.2 plus per-pollster noise learned from each pollster's own past residuals
#   adapt a/b    slow by default (q = a), fast (q = b) on days the momentum flag (with hysteresis) is on,
#                plus per-pollster noise ('nn' = without it)
# Each is scored on
#   - prediction error (as R/replay.R: next poll v estimate the day before + the pollster's house effect);
#   - jumpiness of the live estimate: mean absolute daily change, and direction reversals per 100 days;
#   - the smoothed history (revised with later polls): jumpiness and mean absolute gap to the hindsight benchmark.
# The momentum flag is scored with and without hysteresis: first flag date, days on, and flicker (the number of
# times it switches off and back on).

source("R/replay.R")

VARIANTS <- list(
  "fast" = list(q = 0.15),
  "fast+noise" = list(q = 0.15, firm_noise = TRUE),
  "adapt .05/.30" = list(q = 0.05, q_fast = 0.30, firm_noise = TRUE, adaptive = TRUE),
  "adapt .08/.30" = list(q = 0.08, q_fast = 0.30, firm_noise = TRUE, adaptive = TRUE),
  "adapt .05/.50" = list(q = 0.05, q_fast = 0.50, firm_noise = TRUE, adaptive = TRUE),
  "adapt .08/.30 nn" = list(q = 0.08, q_fast = 0.30, adaptive = TRUE),
  "adapt .06/.30 nn" = list(q = 0.06, q_fast = 0.30, adaptive = TRUE),
  "adapt .10/.30 nn" = list(q = 0.10, q_fast = 0.30, adaptive = TRUE))

# first day on, days on, and times it switched off, for one party between a and b
flag_stats <- function(flags, a, b, party) {
  days <- as.Date(rownames(flags))
  i <- which(days >= a & days <= b)
  on <- flags[i, party] != 0
  first <- if (any(on)) iso(days[i][which(on)[1]]) else NA_character_
  switches <- if (length(on) > 1) sum(on[-length(on)] & !on[-1]) else 0L
  list(first = first, days = sum(on), switches = as.integer(switches))
}

# the momentum check with no hysteresis: on exactly on the days it fires
raw_flags <- function(polls, a, b) {
  days <- seq(a, b, by = "day")
  out <- matrix(0L, length(days), length(MAIN), dimnames = list(iso(days), MAIN))
  for (t in seq_along(days)) {
    m <- momentum(polls, days[t] - 1)
    for (k in MAIN) if (m[[k]]$flag) out[t, k] <- if (m[[k]]$mean_change > 0) 1L else -1L
  }
  out
}

run_v03 <- function(name, polls) {
  cfg <- SETS[[name]]
  start <- cfg$start
  end <- if (is.null(cfg$end)) max(polls$published) else cfg$end
  fa <- cfg$focus[1]; fb <- cfg$focus[2]
  cat(sprintf("\n=== %s (%d polls); focus %s\n", name, nrow(polls), cfg$label))
  fl_h <- momentum_flags(polls, start - 30, end)
  fl_r <- raw_flags(polls, start - 30, end)
  hs <- list()
  for (d in as.list(seq(start, end, by = "day"))) { h <- hindsight(polls, d); if (!is.null(h)) hs[[iso(d)]] <- h }
  scores <- list()
  cat(sprintf("  %-15s %8s %9s | live: %7s %8s | history: %7s %8s %15s\n", "variant", "MAE all", "MAE focus",
              "chg/day", "rev/100d", "chg/day", "rev/100d", "gap v hindsight"))
  for (v in names(VARIANTS)) {
    kw <- VARIANTS[[v]]
    adaptive <- isTRUE(kw$adaptive)
    mae_all <- mae_f <- lj <- lr <- hj <- hr <- gap <- numeric(0)
    for (k in MAIN) {
      r <- kalman_run(polls, start, end, k, q = kw$q, q_fast = kw$q_fast, flags = if (adaptive) fl_h else NULL,
                      firm_noise = isTRUE(kw$firm_noise), smooth = TRUE)
      ok <- r$resid$n_prior >= 3
      res <- abs(r$resid$resid[ok])
      resf <- abs(r$resid$resid[ok & r$resid$date >= fa & r$resid$date <= fb])
      mae_all <- c(mae_all, mean_of(res))
      mae_f <- c(mae_f, if (length(resf)) mean_of(resf) else NaN)
      j <- jumpiness(r$filtered$level); lj <- c(lj, j[1]); lr <- c(lr, j[2])
      j <- jumpiness(r$smoothed$level); hj <- c(hj, j[1]); hr <- c(hr, j[2])
      sm <- setNames(r$smoothed$level, iso(r$smoothed$date))
      dd <- names(hs)[names(hs) %in% names(sm)]
      gap <- c(gap, mean_of(vapply(dd, function(d) abs(sm[[d]] - hs[[d]][[k]]), 0)))
    }
    row <- list(dataset = name, variant = v, mae_all = mean_of(mae_all), mae_focus = mean_of(mae_f),
                live_change_per_day = mean_of(lj), live_reversals_per_100d = mean_of(lr),
                history_change_per_day = mean_of(hj), history_reversals_per_100d = mean_of(hr),
                history_gap_to_hindsight = mean_of(gap))
    scores[[length(scores) + 1]] <- lapply(row, function(x) if (is.double(x)) pyround(x, 3) else x)
    cat(sprintf("  %-15s %8.3f %9.3f | %6s%7.3f %8.1f | %9s%7.3f %8.1f %15.2f\n", v, row$mae_all, row$mae_focus, "",
                row$live_change_per_day, row$live_reversals_per_100d, "", row$history_change_per_day,
                row$history_reversals_per_100d, row$history_gap_to_hindsight))
  }
  flags_out <- list()
  cat("  momentum flag in focus window (first / days on / times it switched off):\n")
  for (k in c("LAB", "CON", "REF")) {
    r1 <- flag_stats(fl_r, fa, fb, k); h1 <- flag_stats(fl_h, fa, fb, k)
    cat(sprintf("    %s: raw %s / %d / %d   hysteresis %s / %d / %d\n", k, if (is.na(r1$first)) "-" else r1$first, r1$days,
                r1$switches, if (is.na(h1$first)) "-" else h1$first, h1$days, h1$switches))
    flags_out[[length(flags_out) + 1]] <- list(dataset = name, party = k, raw_first = r1$first, raw_days = r1$days,
                                               raw_switch_offs = r1$switches, hyst_first = h1$first, hyst_days = h1$days,
                                               hyst_switch_offs = h1$switches)
  }
  wr <- lapply(MAIN, function(k) flag_stats(fl_r, start, end, k))
  wh <- lapply(MAIN, function(k) flag_stats(fl_h, start, end, k))
  tot <- function(l, w) sum(vapply(l, function(x) as.integer(x[[w]]), 0L))
  cat(sprintf("  whole period, all parties: raw %d flag-days, %d switch-offs; hysteresis %d flag-days, %d switch-offs\n",
              tot(wr, "days"), tot(wr, "switches"), tot(wh, "days"), tot(wh, "switches")))
  list(scores, flags_out)
}

main_v03 <- function() {
  allscores <- list(); allflags <- list()
  sets <- test_sets()
  for (name in names(sets)) {
    r <- run_v03(name, sets[[name]])
    allscores <- c(allscores, r[[1]]); allflags <- c(allflags, r[[2]])
  }
  write_pycsv(rbindlist(allscores), outp("replay_v03_scores.csv"))
  write_pycsv(rbindlist(allflags), outp("replay_v03_flags.csv"))
}

if (sys.nframe() == 0) main_v03()
