# The polling average.
#
#   Rscript R/average.R
#
# Writes
# - outputs/average_daily.csv: the published average, one row per day x party. share/sd: the history, smoothed
#   with all polls published so far (revised as polls arrive); the latest day is the live, forward-only estimate.
#   share_realtime/sd_realtime: what the average said on that day at the time. fast_mode: 1 on days the momentum
#   flag was on (the filter runs fast).
# - outputs/average_house_effects.csv: each pollster's estimated lean at the latest date.
# - outputs/average_window_daily.csv: the original (v0.1) windowed average below, kept for comparison and for
#   Restore Britain (averaged only over pollsters that name it).
# - outputs/average_inputs.csv: every poll, whether it was used and why not.
# Why these settings: replay tests across the 2015, 2017, 2019 and 2024 campaigns and 2026
# (R/replay.R, notes/average_method.md).
#
# The v0.1 windowed average (deliberately simple and explainable):
# 1. Polls in: standard GB voting intention, not commissioned by a party or campaign, weighted, main series only
#    (Find Out Now's Restore Britain-named variant and MRPs excluded). Survation uses its GB re-based shares.
#    Shares are re-based to 100 over the parties.
# 2. Each pollster gets one vote per day: the mean of its polls with fieldwork ending in the previous 28 days,
#    weighted by recency (half-life 7 days).
# 3. Pollsters are combined with weights that fade with the age of their latest poll (half-life 14 days).
# 4. Days with fewer than 3 pollsters are left blank.

source("R/common.R")
source("R/methods.R")

WINDOW <- 28; HALF_POLL <- 7.0; HALF_FIRM <- 14.0; MIN_FIRMS <- 3
# chosen by replay (notes/average_method.md): slow and steady normally, fast on days the momentum flag is on
KALMAN_Q <- 0.08; KALMAN_Q_FAST <- 0.30

window_daily <- function(polls) {
  use <- polls[is.na(polls$excluded), ]
  until <- max(use$end)
  rows <- list()
  for (d in as.list(seq(START, until, by = "day"))) {
    age <- as.numeric(d - use$end)
    inw <- which(age >= 0 & age < WINDOW)
    firms <- unique(use$pollster_id[inw])          # in order of first appearance, as a Python dict
    if (length(firms) < MIN_FIRMS) next
    est <- setNames(numeric(length(ALL_PARTIES)), ALL_PARTIES)
    wsum <- 0; rb_num <- 0; rb_den <- 0; npolls <- 0L
    for (f in firms) {
      j <- inw[use$pollster_id[inw] == f]
      a <- age[j]
      x <- 0.5^(a / HALF_POLL)
      tw <- sum(x)
      fw <- 0.5^(min(a) / HALF_FIRM)
      for (k in ALL_PARTIES) est[[k]] <- est[[k]] + fw * (sum(x * use[[k]][j]) / tw)
      wsum <- wsum + fw
      npolls <- npolls + length(j)
      named <- use$rb_named[j]
      if (any(named)) {
        rb_num <- rb_num + fw * sum(x[named] * use$RB[j][named]) / sum(x[named])
        rb_den <- rb_den + fw
      }
    }
    est <- est / wsum
    rb <- if (rb_den) rb_num / rb_den else NA_real_
    rows[[length(rows) + 1]] <- data.frame(date = iso(d), party = ALL_PARTIES, share = pyround(est, 2),
                                           n_firms = length(firms), n_polls = npolls, stringsAsFactors = FALSE)
    n_rb <- sum(vapply(firms, function(f) any(use$rb_named[inw][use$pollster_id[inw] == f]), TRUE))
    rows[[length(rows) + 1]] <- data.frame(date = iso(d), party = "RB_named_only", share = pyround(rb, 2),
                                           n_firms = as.integer(n_rb), n_polls = NA_integer_, stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

kalman_daily <- function() {
  polls <- with_prev(load_tracker())
  end <- max(polls$published)
  flags <- momentum_flags(polls, START - 30, end)
  rows <- list(); house <- list()
  for (k in MAIN) {
    r <- kalman_run(polls, START, end, k, q = KALMAN_Q, q_fast = KALMAN_Q_FAST, flags = flags, smooth = TRUE)
    f <- r$filtered
    s <- r$smoothed[match(f$date, r$smoothed$date), ]
    fm <- ifelse(iso(f$date) %in% rownames(flags), flags[match(iso(f$date), rownames(flags)), k], 0L)
    rows[[k]] <- data.frame(date = iso(f$date), party = k, share = pyround(s$level, 2), sd = pyround(s$sd, 2),
                            share_realtime = pyround(f$level, 2), sd_realtime = pyround(f$sd, 2),
                            fast_mode = as.integer(fm != 0), stringsAsFactors = FALSE)
    # leans relative to the other pollsters: centre the house effects, and take their uncertainty from the
    # filter's covariance (the uncertainty shared by every pollster, about the overall level, cancels out)
    hs <- r$x[-1]
    m <- length(hs)
    A <- diag(m) - matrix(1, m, m) / m
    cov <- A %*% r$P[-1, -1, drop = FALSE] %*% t(A)
    lean <- as.vector(A %*% hs)
    house[[k]] <- data.frame(as_of = iso(end), party = k, pollster_id = r$firms, house_effect = pyround(hs, 2),
                             lean = pyround(lean, 2), lean_sd = pyround(sqrt(diag(cov)), 2), stringsAsFactors = FALSE)
  }
  list(rows = do.call(rbind, rows), house = do.call(rbind, house))
}

main <- function() {
  polls <- average_inputs()
  k <- kalman_daily()
  write_pycsv(k$rows, outp("average_daily.csv"))
  write_pycsv(k$house, outp("average_house_effects.csv"))
  last <- max(k$rows$date)
  l <- k$rows[k$rows$date == last, ]
  cat(sprintf("Kalman average, %s: %s\n", last,
              paste(sprintf("%s %.1f (±%.1f)", l$party, l$share, 1.96 * l$sd), collapse = ", ")))
  rows <- window_daily(polls)
  write_pycsv(rows, outp("average_window_daily.csv"))
  inp <- polls[order(polls$end, method = "radix"), ]
  out <- data.frame(poll_id = inp$poll_id, pollster_id = inp$pollster_id, fieldwork_end = iso(inp$end),
                    included = is.na(inp$excluded), excluded_reason = ifelse(is.na(inp$excluded), "", inp$excluded),
                    stringsAsFactors = FALSE)
  for (p in ALL_PARTIES) out[[p]] <- pyround(inp[[p]], 2)
  write_pycsv(out, outp("average_inputs.csv"))
  last <- max(rows$date)
  lw <- rows[rows$date == last, ]
  show <- lw[lw$party %in% c(MAIN, "RB_named_only") & !is.na(lw$share), ]
  show <- show[order(match(show$party, c(MAIN, "RB_named_only"))), ]
  cat(sprintf("Window average (v0.1), %s (%d firms): %s\n", last, lw$n_firms[1],
              paste(sprintf("%s %.1f", show$party, show$share), collapse = ", ")))
  cat(sprintf("inputs: %d polls included, %d excluded\n", sum(is.na(polls$excluded)), sum(!is.na(polls$excluded))))
}

if (sys.nframe() == 0) main()
