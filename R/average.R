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
  use <- polls %>% filter(is.na(excluded))
  map_dfr(as.list(seq(START, max(use$end), by = "day")), function(d) {
    recent <- use %>%
      mutate(age = as.numeric(d - end)) %>%
      filter(age >= 0, age < WINDOW)
    if (n_distinct(recent$pollster_id) < MIN_FIRMS) return(NULL)
    # one vote per pollster: its polls weighted by recency, the pollster weighted by the age of its latest poll
    firms <- recent %>%
      mutate(firm = fct_inorder(pollster_id), x = 0.5^(age / HALF_POLL)) %>%
      group_by(firm) %>%
      summarise(rb_sum = sum(x[rb_named] * RB[rb_named]), rb_weight = sum(x[rb_named]), rb_named = any(rb_named),
                fw = 0.5^(min(age) / HALF_FIRM), n_polls = n(),
                across(all_of(ALL_PARTIES), ~ sum(x * .x) / sum(x)))
    est <- firms %>%
      summarise(across(all_of(ALL_PARTIES), ~ sum(fw * .x) / sum(fw))) %>%
      pivot_longer(everything(), names_to = "party", values_to = "share")
    named <- firms %>% filter(rb_named)
    rb <- if (nrow(named)) sum(named$fw * named$rb_sum / named$rb_weight) / sum(named$fw) else NA_real_
    bind_rows(
      est %>% mutate(date = iso(d), share = round_to(share, 2), n_firms = nrow(firms), n_polls = sum(firms$n_polls)),
      tibble(date = iso(d), party = "RB_named_only", share = round_to(rb, 2), n_firms = nrow(named), n_polls = NA_integer_)) %>%
      select(date, party, share, n_firms, n_polls)
  })
}

kalman_daily <- function() {
  polls <- with_prev(load_tracker())
  end <- max(polls$published)
  flags <- momentum_flags(polls, START - 30, end)
  fits <- map(set_names(MAIN), ~ kalman_run(polls, START, end, .x, q = KALMAN_Q, q_fast = KALMAN_Q_FAST,
                                            flags = flags, smooth = TRUE))
  daily <- imap_dfr(fits, function(r, k) {
    fast <- tibble(date = rownames(flags), fast = flags[, k] != 0)
    r$filtered %>%
      left_join(r$smoothed, by = "date", suffix = c("_realtime", "")) %>%
      mutate(date = iso(date)) %>%
      left_join(fast, by = "date") %>%
      transmute(date, party = k, share = round_to(level, 2), sd = round_to(sd, 2),
                share_realtime = round_to(level_realtime, 2), sd_realtime = round_to(sd_realtime, 2),
                fast_mode = as.integer(coalesce(fast, FALSE)))
  })
  # leans relative to the other pollsters: centre the house effects, and take their uncertainty from the
  # filter's covariance (the uncertainty shared by every pollster, about the overall level, cancels out)
  house <- imap_dfr(fits, function(r, k) {
    hs <- r$x[-1]
    m <- length(hs)
    A <- diag(m) - matrix(1, m, m) / m
    cov <- A %*% r$P[-1, -1, drop = FALSE] %*% t(A)
    tibble(as_of = iso(end), party = k, pollster_id = r$firms, house_effect = round_to(hs, 2),
           lean = round_to(as.vector(A %*% hs), 2), lean_sd = round_to(sqrt(diag(cov)), 2))
  })
  list(daily = daily, house = house)
}

main <- function() {
  polls <- average_inputs()
  k <- kalman_daily()
  save_csv(k$daily, outp("average_daily.csv"))
  save_csv(k$house, outp("average_house_effects.csv"))
  latest <- k$daily %>% filter(date == max(date))
  cat(sprintf("Kalman average, %s: %s\n", latest$date[1],
              str_c(sprintf("%s %.1f (±%.1f)", latest$party, latest$share, 1.96 * latest$sd), collapse = ", ")))

  window <- window_daily(polls)
  save_csv(window, outp("average_window_daily.csv"))
  polls %>%
    arrange(end) %>%
    transmute(poll_id, pollster_id, fieldwork_end = iso(end), included = is.na(excluded),
              excluded_reason = coalesce(excluded, ""), across(all_of(ALL_PARTIES), ~ round_to(.x, 2))) %>%
    save_csv(outp("average_inputs.csv"))
  shown <- window %>%
    filter(date == max(date)) %>%
    filter(party %in% c(MAIN, "RB_named_only"), !is.na(share)) %>%
    arrange(match(party, c(MAIN, "RB_named_only")))
  cat(sprintf("Window average (v0.1), %s (%d firms): %s\n", max(window$date), shown$n_firms[1],
              str_c(sprintf("%s %.1f", shown$party, shown$share), collapse = ", ")))
  cat(sprintf("inputs: %d polls included, %d excluded\n", sum(is.na(polls$excluded)), sum(!is.na(polls$excluded))))
}

if (sys.nframe() == 0) main()
