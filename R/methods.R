# Averaging methods and the momentum check, written to run 'as of' any day using only polls published by then
# (no hindsight). Used live (R/average.R, R/momentum.R, R/groups.R, R/undecided.R) and in the replay tests.
#
# A set of polls is a data frame: poll_id, firm, end (Date), published (Date), n (integer, NA if unknown),
# plus one column per party with its share (%). Rows are sorted by publication date, then pollster.

# ---------------------------------------------------------------- loading

# Every poll in headlines_wide.csv, with whether the average uses it and why not, and its shares re-based to
# 100 over the parties (GB-only shares where a pollster gives them, e.g. Survation).
average_inputs <- function() {
  polls <- read_chr(outp("polls.csv"))
  polls <- polls[!duplicated(polls$poll_id, fromLast = TRUE), ]       # later rows win, as a Python dict does
  rownames(polls) <- polls$poll_id
  w <- read_chr(outp("headlines_wide.csv"))
  w <- w[w$poll_id %in% polls$poll_id & w$fieldwork_end != "", ]
  p <- polls[w$poll_id, ]
  why <- rep(NA_character_, nrow(w))
  col <- function(d, k) if (k %in% names(d)) d[[k]] else rep("", nrow(d))
  set_why <- function(cond, reason) { i <- is.na(why) & cond; why[i] <<- reason[if (length(reason) > 1) i else 1] }
  set_why(w$fieldwork_end < iso(START), "before the 2024 general election")
  set_why(col(p, "series") != "" & col(p, "series") != p$pollster_id, "variant series")
  set_why(!(col(p, "poll_type") %in% c("", "standard_vi")), col(p, "poll_type"))
  set_why(col(p, "commissioner_type") %in% c("party", "campaign"), paste0("commissioned (", col(p, "commissioner_type"), ")"))
  set_why(tolower(col(p, "weighted")) == "false", "unweighted")
  gb <- sapply(ALL_PARTIES, function(k) num(col(w, paste0(k, "_gb"))))
  pl <- sapply(ALL_PARTIES, function(k) num(col(w, k)))
  if (nrow(w) == 1) { gb <- matrix(gb, 1); pl <- matrix(pl, 1); colnames(gb) <- colnames(pl) <- ALL_PARTIES }
  use_gb <- rowSums(!is.na(gb)) > 0
  sh <- pl
  sh[use_gb, ] <- gb[use_gb, ]
  sh[is.na(sh)] <- 0
  tot <- rowSums(sh)                       # left to right, as Python's sum()
  set_why(tot <= 0, "no headline")
  ok <- tot > 0
  sh[ok, ] <- sh[ok, ] / tot[ok] * 100
  out <- data.frame(poll_id = w$poll_id, pollster_id = p$pollster_id, end = as.Date(w$fieldwork_end),
                    rb_named = tolower(col(w, "rb_named")) == "true", excluded = why, stringsAsFactors = FALSE)
  cbind(out, as.data.frame(sh))
}

# The polls the average uses, with publication dates: the upload/post date where we have it, but never before
# fieldwork ended; if missing or implausibly late (re-uploads), fieldwork end + 2 days; and never later than the
# day we first downloaded the poll (so never in the future).
load_tracker <- function(include_all = FALSE) {
  inp <- average_inputs()
  if (!include_all) inp <- inp[is.na(inp$excluded), ]
  polls <- read_chr(outp("polls.csv"))
  polls <- polls[!duplicated(polls$poll_id, fromLast = TRUE), ]
  rownames(polls) <- polls$poll_id
  meta <- polls[inp$poll_id, ]
  pub <- as.Date(substr(meta$published_date, 1, 10), optional = TRUE)
  bad <- is.na(pub) | pub < inp$end | as.numeric(pub - inp$end) > 14
  pub[bad] <- inp$end[bad] + 2
  seen <- as.Date(substr(meta$scraped_at, 1, 10), optional = TRUE)
  cap <- !is.na(seen) & seen >= inp$end
  pub[cap] <- pmin(pub[cap], seen[cap])
  n <- ifelse(meta$sample_size_vi_unweighted != "", meta$sample_size_vi_unweighted, meta$sample_size_total)
  out <- data.frame(poll_id = inp$poll_id, firm = inp$pollster_id, end = inp$end, published = pub,
                    n = ifelse(n != "", as.integer(trunc(num(n))), NA_integer_), stringsAsFactors = FALSE)
  out <- cbind(out, inp[, ALL_PARTIES])
  out <- out[order(out$published, crank(out$firm), method = "radix"), ]
  rownames(out) <- NULL
  out
}

share_of <- function(polls, party) if (party %in% names(polls)) polls[[party]] else rep(0, nrow(polls))

# ---------------------------------------------------------------- the Kalman filter

# One pass of the filter over every day from the first publication to `end`, one party at a time.
#
# State: the true level L (a random walk, daily variance q) plus one house effect per pollster (random walk
# with small daily variance qh, prior N(0, sd_h^2)). A poll from firm f measures L + h_f, with noise = sampling
# variance (design effect deff) + tau^2 non-sampling noise. A firm's house effect is learned from its own polls
# relative to the others, so a new poll moves L mostly by how far it departs from that firm's own recent level,
# and many firms moving together move L quickly.
#
# - q: daily variance of true opinion. With `flags` (from momentum_flags) and `q_fast`, the filter uses q_fast
#   on days the momentum check is on: slow and steady normally, fast when firms move together.
# - firm_noise: scale each firm's non-sampling noise by its own scatter (its last `noise_window` residuals).
# - smooth: also return the Rauch-Tung-Striebel smoothed history (revised with later polls; the last day equals
#   the live, forward-only estimate).
# Returns list(filtered, smoothed: data frames date/level/sd from `start`; resid; x, P, firms: the final state).
kalman_run <- function(polls, start, end, party, q = 0.15, q_fast = NULL, flags = NULL, firm_noise = FALSE,
                       smooth = FALSE, noise_window = 15, noise_min = 5,
                       qh = 0.002, sd_h = 2.5, tau = 1.0, deff = 2.0, sd_l0 = 10.0) {
  firms <- sort(unique(polls$firm), method = "radix")
  y_all <- share_of(polls, party)
  first <- polls$published <= start + 30
  l0 <- if (any(first)) np_sum(y_all[first]) / sum(first) else 25.0
  m <- length(firms) + 1
  x <- c(l0, rep(0, m - 1))
  P <- diag(c(sd_l0^2, rep(sd_h^2, m - 1)), m)
  fi <- match(polls$firm, firms) + 1
  by_day <- split(seq_len(nrow(polls)), as.integer(polls$published))
  d0 <- min(polls$published)
  ndays <- as.integer(end - d0) + 1
  f_level <- f_sd <- rep(NA_real_, ndays)
  if (smooth) { XP <- XF <- vector("list", ndays); PP <- PF <- vector("list", ndays) }
  hist_r <- hist_s <- lapply(firms, function(f) numeric(0)); names(hist_r) <- names(hist_s) <- firms
  resid_rows <- list()
  counts <- setNames(integer(length(firms)), firms)
  fl_days <- if (!is.null(flags)) rownames(flags) else character(0)
  prev_day <- NULL
  for (t in seq_len(ndays)) {
    d <- d0 + (t - 1)
    fast <- FALSE
    if (!is.null(q_fast) && !is.null(flags)) {
      key <- iso(d)
      if (key %in% fl_days && party %in% colnames(flags)) fast <- flags[key, party] != 0
    }
    qd <- if (fast) q_fast else q
    if (!is.null(prev_day) && d > prev_day) {
      k <- as.numeric(d - prev_day)
      P[1, 1] <- P[1, 1] + qd * k
      if (m > 1) for (i in 2:m) P[i, i] <- P[i, i] + qh * k
    }
    prev_day <- d
    if (smooth) { XP[[t]] <- x; PP[[t]] <- P }
    for (j in by_day[[as.character(as.integer(d))]]) {
      f <- polls$firm[j]
      tau_j <- tau
      if (firm_noise && length(hist_r[[f]]) >= noise_min) {
        h <- tail(seq_along(hist_r[[f]]), noise_window)
        ratio <- sum(hist_r[[f]][h]) / sum(hist_s[[f]][h])
        tau_j <- tau * sqrt(min(4.0, max(0.5, ratio)))
      }
      i <- fi[j]
      y <- y_all[j]
      p <- min(max(y / 100, 0.01), 0.99)
      n <- polls$n[j]
      if (is.na(n) || n == 0) n <- 1500
      R <- p * (1 - p) / (n / deff) * 1e4 + tau_j^2
      v <- P[1, ] + P[i, ]                    # H %*% P
      S <- (v[1] + v[i]) + R
      K <- (P[, 1] + P[, i]) / S              # P %*% H / S
      resid <- y - (x[1] + x[i])
      x <- x + K * resid
      P <- P - outer(K, v)
      if (d >= start) resid_rows[[length(resid_rows) + 1]] <- list(d, f, resid, counts[[f]])
      hist_r[[f]] <- c(hist_r[[f]], resid^2)
      hist_s[[f]] <- c(hist_s[[f]], S)
      counts[[f]] <- counts[[f]] + 1L
    }
    if (smooth) { XF[[t]] <- x; PF[[t]] <- P }
    f_level[t] <- x[1]
    f_sd[t] <- sqrt(P[1, 1])
  }
  dates <- d0 + (seq_len(ndays) - 1)
  keep <- dates >= start
  filtered <- data.frame(date = dates[keep], level = f_level[keep], sd = f_sd[keep])
  smoothed <- NULL
  if (smooth) {
    s_level <- s_sd <- rep(NA_real_, ndays)
    xs <- XF[[ndays]]; Ps <- PF[[ndays]]
    s_level[ndays] <- xs[1]; s_sd[ndays] <- sqrt(Ps[1, 1])
    if (ndays > 1) for (t in (ndays - 1):1) {
      C <- t(solve(PP[[t + 1]], t(PF[[t]])))   # Pf %*% inverse(Pp next); the transition is the identity
      xs <- XF[[t]] + as.vector(C %*% (xs - XP[[t + 1]]))
      Ps <- PF[[t]] + C %*% (Ps - PP[[t + 1]]) %*% t(C)
      s_level[t] <- xs[1]; s_sd[t] <- sqrt(max(Ps[1, 1], 0))
    }
    keep_s <- keep
    keep_s[ndays] <- TRUE
    smoothed <- data.frame(date = dates[keep_s], level = s_level[keep_s], sd = s_sd[keep_s])
  }
  resid <- if (length(resid_rows)) data.frame(
    date = do.call(c, lapply(resid_rows, `[[`, 1)), firm = vapply(resid_rows, `[[`, "", 2),
    resid = vapply(resid_rows, `[[`, 0, 3), n_prior = vapply(resid_rows, function(r) as.integer(r[[4]]), 0L)) else NULL
  list(filtered = filtered, smoothed = smoothed, resid = resid, x = x, P = P, firms = firms)
}

# ---------------------------------------------------------------- momentum check

# For each poll, the same pollster's previous poll (published before it and within max_gap days): the latest by
# publication date, then fieldwork end; the earlier-listed one if they tie.
prev_index <- function(polls, max_gap = 60) {
  prev <- rep(NA_integer_, nrow(polls))
  for (f in unique(polls$firm)) {
    idx <- which(polls$firm == f)
    for (j in idx) {
      gap <- as.numeric(polls$published[j] - polls$published[idx])
      cand <- idx[gap > 0 & gap <= max_gap]
      if (!length(cand)) next
      best <- cand[1]
      for (c in cand[-1]) {
        if (polls$published[c] > polls$published[best] ||
            (polls$published[c] == polls$published[best] && polls$end[c] > polls$end[best])) best <- c
      }
      prev[j] <- best
    }
  }
  prev
}
with_prev <- function(polls) { attr(polls, "prev") <- prev_index(polls); polls }

# Two-sided exact sign test: the chance of a split at least this lopsided if up and down were 50:50
sign_p <- function(k, n) min(1.0, 2 * sum(choose(n, 0:min(k, n - k))) / 2^n)

# Are pollsters moving against their own previous polls? For every poll published in the `lookback` days to
# `day`, compare it with the same pollster's previous poll. Per party: how many went up (by more than half a
# point) or down, the mean change, and a sign test. House effects cancel because each comparison is within one
# pollster. Flag when p < p_cut and the mean change is at least `min_move` points.
momentum <- function(polls, day, lookback = 7, parties = MAIN, min_polls = 4, p_cut = 0.05, min_move = 1.0) {
  prev <- attr(polls, "prev")
  if (is.null(prev)) prev <- prev_index(polls)
  recent <- which(polls$published > day - lookback & polls$published <= day)
  pairs <- recent[!is.na(prev[recent])]
  firms <- sort(unique(polls$firm[pairs]), method = "radix")
  out <- list()
  for (k in parties) {
    s <- share_of(polls, k)
    ds <- s[pairs] - s[prev[pairs]]
    up <- sum(ds > 0.5); down <- sum(ds < -0.5)
    nn <- up + down
    pval <- if (nn) sign_p(up, nn) else 1.0
    mean <- if (length(ds)) sum(ds) / length(ds) else 0.0
    out[[k]] <- list(n_polls = length(ds), up = as.integer(up), down = as.integer(down), same = as.integer(length(ds) - nn),
                     mean_change = mean, p = pval,
                     flag = length(ds) >= min_polls && pval < p_cut && abs(mean) >= min_move, firms = firms)
  }
  out
}

# The momentum flag with hysteresis, as known on each day (from polls published the day before): switches on
# when the check fires (p < on_p, mean change >= min_move, at least 4 polls) and stays on until the evidence has
# clearly gone (p > off_p, mean change < off_move, or a reversal). Returns a matrix, one row per day (named by
# date), one column per party: +1 or -1 while on (the direction), 0 when off.
momentum_flags <- function(polls, start, end, on_p = 0.05, off_p = 0.2, min_move = 1.0, off_move = 0.5, ...) {
  if (is.null(attr(polls, "prev"))) polls <- with_prev(polls)
  days <- seq(start, end, by = "day")
  out <- matrix(0L, length(days), length(MAIN), dimnames = list(iso(days), MAIN))
  state <- setNames(integer(length(MAIN)), MAIN)
  for (t in seq_along(days)) {
    m <- momentum(polls, days[t] - 1, p_cut = on_p, min_move = min_move, ...)
    for (k in MAIN) {
      x <- m[[k]]
      sgn <- if (x$mean_change > 0) 1L else -1L
      if (state[[k]] == 0 && x$flag) state[[k]] <- sgn
      else if (state[[k]] != 0 && (x$p > off_p || abs(x$mean_change) < off_move || sgn != state[[k]])) state[[k]] <- 0L
    }
    out[t, ] <- state
  }
  out
}

# ---------------------------------------------------------------- used by the replay tests only

# Test-set polls (Wikipedia lists for past elections, testdata/): publication assumed fieldwork end + 1 day
load_testset <- function(path) {
  r <- read_chr(path)
  ks <- c("CON", "LAB", "LD", "SNP", "GRN", "REF", "PC", "OTH")
  sh <- sapply(ks, function(k) { v <- num(r[[k]]); v[is.na(v)] <- 0; v })
  tot <- rowSums(sh)
  tot[tot == 0] <- 100
  out <- data.frame(poll_id = r$poll_id, firm = r$pollster_id, end = as.Date(r$fieldwork_end),
                    published = as.Date(r$published_assumed),
                    n = ifelse(r$sample_size != "", suppressWarnings(as.integer(r$sample_size)), NA_integer_),
                    stringsAsFactors = FALSE)
  out <- cbind(out, as.data.frame(sh / tot * 100))
  out <- out[order(out$published, crank(out$firm)), ]
  rownames(out) <- NULL
  out
}

# The v0.1 windowed average on one day, from polls published by then (NULL if fewer than 3 pollsters)
window_average <- function(polls, day, window = 28, half_poll = 7.0, half_firm = 14.0, min_firms = 3) {
  age <- as.numeric(day - polls$end)
  ok <- which(polls$published <= day & age >= 0 & age < window)
  firms <- unique(polls$firm[ok])
  if (length(firms) < min_firms) return(NULL)
  est <- setNames(numeric(length(MAIN)), MAIN); wsum <- 0
  for (f in firms) {
    j <- ok[polls$firm[ok] == f]
    w <- 0.5^(age[j] / half_poll)
    tw <- sum(w)
    fw <- 0.5^(min(age[j]) / half_firm)
    for (k in MAIN) est[[k]] <- est[[k]] + fw * sum(w * share_of(polls, k)[j]) / tw
    wsum <- wsum + fw
  }
  est / wsum
}

# The forward-only filter as first built (v0.2): pollsters join the state when their first poll arrives, and
# with adaptive = TRUE the level moves 6 times faster on days the momentum check fires.
# Returns list(level: named by date from `start`, resid: data frame of each poll's pre-update residual and how many
# polls that pollster had before it).
kalman_forward <- function(polls, start, end, party, q = 0.04, adaptive = FALSE,
                           qh = 0.002, sd_h = 2.5, tau = 1.0, deff = 2.0, sd_l0 = 10.0) {
  y_all <- share_of(polls, party)
  first <- polls$published <= start + 30
  x <- if (any(first)) np_sum(y_all[first]) / sum(first) else 25.0
  P <- matrix(sd_l0^2, 1, 1)
  firms <- character(0)
  by_day <- split(seq_len(nrow(polls)), as.integer(polls$published))
  d0 <- min(polls$published)
  ndays <- as.integer(end - d0) + 1
  level <- rep(NA_real_, ndays)
  rd <- integer(0); rf <- character(0); rr <- numeric(0); rn <- integer(0)
  counts <- list()
  prev_day <- NULL
  for (t in seq_len(ndays)) {
    d <- d0 + (t - 1)
    scale <- 1.0
    if (adaptive) {
      m <- momentum(polls, d - 1, parties = party)[[party]]
      if (m$flag) scale <- 6.0
    }
    if (!is.null(prev_day) && d > prev_day) {
      k <- as.numeric(d - prev_day)
      P[1, 1] <- P[1, 1] + q * scale * k
      if (length(x) > 1) for (i in 2:length(x)) P[i, i] <- P[i, i] + qh * k
    }
    prev_day <- d
    for (j in by_day[[as.character(as.integer(d))]]) {
      f <- polls$firm[j]
      if (!(f %in% firms)) {
        firms <- c(firms, f)
        m1 <- length(x)
        x <- c(x, 0)
        P2 <- matrix(0, m1 + 1, m1 + 1)
        P2[1:m1, 1:m1] <- P
        P2[m1 + 1, m1 + 1] <- sd_h^2
        P <- P2
      }
      i <- match(f, firms) + 1
      y <- y_all[j]
      p <- min(max(y / 100, 0.01), 0.99)
      n <- polls$n[j]
      if (is.na(n) || n == 0) n <- 1500
      R <- p * (1 - p) / (n / deff) * 1e4 + tau^2
      v <- P[1, ] + P[i, ]
      S <- (v[1] + v[i]) + R
      K <- (P[, 1] + P[, i]) / S
      resid <- y - (x[1] + x[i])
      x <- x + K * resid
      P <- P - outer(K, v)
      c0 <- if (is.null(counts[[f]])) 0L else counts[[f]]
      rd <- c(rd, as.integer(d)); rf <- c(rf, f); rr <- c(rr, resid); rn <- c(rn, c0)
      counts[[f]] <- c0 + 1L
    }
    level[t] <- x[1]
  }
  dates <- d0 + (seq_len(ndays) - 1)
  keep <- dates >= start
  list(level = setNames(level[keep], iso(dates[keep])),
       resid = data.frame(date = as.Date(rd, origin = "1970-01-01"), firm = rf, resid = rr, n_prior = rn, stringsAsFactors = FALSE))
}

# Mean absolute day-to-day change, and direction reversals per 100 days (moves under 0.05 points ignored)
jumpiness <- function(v) {
  ch <- diff(v)
  mv <- ch[abs(ch) >= 0.05]
  rev <- if (length(mv) > 1) sum((mv[-1] > 0) != (mv[-length(mv)] > 0)) else 0
  c(if (length(ch)) sum(abs(ch)) / length(ch) else 0, if (length(v)) rev / length(v) * 100 else 0)
}
