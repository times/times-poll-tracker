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

# a plain mean (sum / n): mean() adds a correction pass, which would move the published scores in the last digit
mean_of <- function(x) sum(x) / length(x)

# centred 15-day mean of every poll by fieldwork date (uses later polls: the after-the-fact benchmark)
hindsight <- function(polls, day, half = 7) {
  near <- polls %>% filter(abs(as.numeric(end - day)) <= half)
  if (nrow(near) < 3) return(NULL)
  map_dbl(set_names(MAIN), ~ mean_of(near[[.x]]))
}

test_sets <- function() {
  years <- c(2015, 2017, 2019, 2024)
  c(map(set_names(years, str_c("ge", years)),
        ~ with_prev(load_testset(file.path(REPO, "testdata", sprintf("wiki_ge%d_polls.csv", .x))))),
    list(live = with_prev(load_tracker())))
}

# For a level-only method: each poll's miss against the estimate the day before plus its pollster's offset (the
# mean of that pollster's last 6 misses). One row per poll and party with at least 3 earlier misses.
predictive_errors <- function(polls, est_by_day, start, focus) {
  polls %>%
    mutate(day_before = iso(published - 1)) %>%
    filter(day_before %in% names(est_by_day), published >= start) %>%
    pivot_longer(all_of(MAIN), names_to = "party", values_to = "share") %>%
    mutate(raw = share - map2_dbl(day_before, party, ~ est_by_day[[.x]][[.y]])) %>%
    group_by(firm, party) %>%
    mutate(offset = map_dbl(row_number(), ~ if (.x > 3) mean_of(raw[max(1, .x - 6):(.x - 1)]) else NA_real_)) %>%
    ungroup() %>%
    filter(!is.na(offset)) %>%
    transmute(party, err = abs(raw - offset), in_focus = published >= focus[1] & published <= focus[2])
}

# Run the forward-only filter for each party; each poll's pre-update miss (house effect included) is its error
kalman_errors <- function(polls, start, end, focus, kw) {
  fits <- map(set_names(MAIN), ~ kalman_forward(polls, start, end, .x, q = kw$q, adaptive = isTRUE(kw$adaptive)))
  errs <- imap_dfr(fits, ~ .x$resid %>%
                     filter(n_prior >= 3, date >= start) %>%
                     transmute(party = .y, err = abs(resid), in_focus = date >= focus[1] & date <= focus[2]))
  days <- names(fits[[1]]$level)
  list(errs = errs, series = map(set_names(days), function(d) map_dbl(fits, ~ .x$level[[d]])))
}

# mean absolute error by party, over the whole period and the focus window (NaN where there are none)
score_method <- function(errs) {
  by_party <- map(set_names(MAIN), function(k) {
    e <- errs %>% filter(party == k)
    list(all = mean_of(e$err), focus = mean_of(e$err[e$in_focus]), n_focus = sum(e$in_focus))
  })
  with_focus <- keep(by_party, ~ .x$n_focus > 0)
  list(all = mean_of(map_dbl(by_party, "all")), focus = mean_of(map_dbl(with_focus, "focus")),
       per = map_dbl(by_party, "focus"), n_focus = by_party$LAB$n_focus)
}

run_set <- function(name, polls) {
  cfg <- SETS[[name]]
  start <- cfg$start
  end <- if (is.null(cfg$end)) max(polls$published) else cfg$end
  focus <- cfg$focus
  cat(sprintf("\n=== %s: %d polls, %d firms; focus %s\n", name, nrow(polls), n_distinct(polls$firm), cfg$label))

  wdays <- seq(start - 60, end, by = "day")
  window <- map(set_names(as.list(wdays), iso(wdays)), ~ window_average(polls, .x))
  results <- list("window_avg (v0.1)" = predictive_errors(polls, window, start, focus))
  series <- list("window_avg (v0.1)" = compact(window[iso(wdays[wdays >= start])]))
  for (label in names(KALMAN)) {
    e <- kalman_errors(polls, start, end, focus, KALMAN[[label]])
    results[[label]] <- e$errs
    series[[label]] <- e$series
  }

  # 1. predictive error table
  cat("\nMean absolute error predicting each firm's next poll (points), all parties averaged:\n")
  cat(sprintf("  %-22s %13s %13s   per party (focus): %s\n", "method", "whole period", "focus window",
              str_c(sprintf("%5s", MAIN), collapse = " ")))
  scores <- imap_dfr(results, function(errs, m) {
    s <- score_method(errs)
    cat(sprintf("  %-22s %13.2f %13.2f   %s%s\n", m, s$all, s$focus, strrep(" ", 20),
                str_c(sprintf("%5.2f", s$per), collapse = " ")))
    tibble(dataset = name, method = m, mae_all = round_to(s$all, 3), mae_focus = round_to(s$focus, 3),
           !!!set_names(as.list(round_to(s$per, 3)), str_c("mae_focus_", MAIN)), n_focus = s$n_focus)
  })

  # 2. snapshots on key dates, as known that day, v hindsight
  cat("\nLabour / populist right (UKIP, Brexit Party, Reform) on key dates, as known that day, v hindsight:\n")
  cat(sprintf("  %-10s %s %17s\n", "date", str_c(sprintf("%17s", str_sub(names(series), 1, 16)), collapse = " "), "hindsight"))
  snaps <- cfg$keys %>%
    keep(~ .x <= end) %>%
    as.list() %>%
    map_dfr(function(d) {
      hs <- hindsight(polls, d)
      known <- map(series, ~ .x[[iso(d)]])
      cells <- map_chr(known, ~ if (!is.null(.x)) sprintf("%5.1f / %5.1f", .x[["LAB"]], .x[["REF"]]) else sprintf("%13s", "-"))
      if (!is.null(hs)) cat(sprintf("  %-10s %s %7.1f / %5.1f\n", iso(d), str_c(sprintf("%17s", cells), collapse = " "),
                                    hs[["LAB"]], hs[["REF"]]))
      else cat("\n")
      c(compact(known), if (!is.null(hs)) list(hindsight = hs)) %>%
        imap_dfr(~ tibble(dataset = name, date = iso(d), method = .y, !!!as.list(round_to(.x, 2))))
    })

  # 3. momentum flags in the focus window: first flag, then days flagged
  cat("\nMomentum check in the focus window (first flag, then days flagged):\n")
  flags <- seq(focus[1], min(focus[2], end), by = "day") %>%
    as.list() %>%
    map_dfr(function(d) {
      momentum(polls, d) %>%
        keep(~ .x$flag) %>%
        imap_dfr(~ tibble(dataset = name, date = iso(d), party = .y, direction = if (.x$mean_change > 0) "up" else "down",
                          up = .x$up, down = .x$down, n_polls = .x$n_polls,
                          mean_change = round_to(.x$mean_change, 2), p = round_to(.x$p, 4)))
    })
  walk(MAIN, function(k) {
    fk <- if (nrow(flags)) flags %>% filter(party == k) else flags
    if (nrow(fk)) {
      f0 <- fk[1, ]
      cat(sprintf("  %-4s first %s (%s: %d of %d polls, mean %+.1f, p=%.3f); flagged on %d days\n", k, f0$date, f0$direction,
                  if (f0$direction == "down") f0$down else f0$up, f0$n_polls, f0$mean_change, f0$p, nrow(fk)))
    } else cat(sprintf("  %-4s never flagged\n", k))
  })

  # daily series for the charts
  daily <- bind_rows(
    imap_dfr(series, function(s, m) {
      imap_dfr(s[sort(names(s), method = "radix")], ~ tibble(dataset = name, method = m, date = .y, !!!as.list(round_to(.x, 2))))
    }),
    seq(start, end, by = "day") %>%
      as.list() %>%
      map_dfr(function(d) {
        hs <- hindsight(polls, d)
        if (!is.null(hs)) tibble(dataset = name, method = "hindsight", date = iso(d), !!!as.list(round_to(hs, 2)))
      }))
  list(scores = scores, snaps = snaps, flags = flags, daily = daily)
}

main <- function() {
  results <- imap(test_sets(), ~ run_set(.y, .x))
  files <- c(scores = "replay_scores.csv", snaps = "replay_snapshots.csv", flags = "replay_momentum_flags.csv",
             daily = "replay_daily.csv")
  iwalk(files, function(f, part) {
    rows <- map_dfr(results, part)
    if (nrow(rows)) save_csv(rows, outp(f))
  })
}

if (sys.nframe() == 0) main()
