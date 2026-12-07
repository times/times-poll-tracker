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
  on <- flags[days >= a & days <= b, party] != 0
  in_window <- days[days >= a & days <= b]
  list(first = if (any(on)) iso(in_window[which(on)[1]]) else NA_character_, days = sum(on),
       switches = as.integer(sum(head(on, -1) & !tail(on, -1))))
}

# the momentum check with no hysteresis: on exactly on the days it fires
raw_flags <- function(polls, a, b) {
  days <- seq(a, b, by = "day")
  days %>%
    as.list() %>%
    map(~ momentum(polls, .x - 1) %>% map_int(function(m) if (m$flag) (if (m$mean_change > 0) 1L else -1L) else 0L)) %>%
    do.call(rbind, .) %>%
    `dimnames<-`(list(iso(days), MAIN))
}

score_variant <- function(polls, kw, start, end, fa, fb, flags, hs) {
  per_party <- map_dfr(MAIN, function(k) {
    r <- kalman_run(polls, start, end, k, q = kw$q, q_fast = kw$q_fast, flags = if (isTRUE(kw$adaptive)) flags,
                    firm_noise = isTRUE(kw$firm_noise), smooth = TRUE)
    resid <- r$resid %>% filter(n_prior >= 3)
    focus <- resid %>% filter(date >= fa, date <= fb)
    smoothed <- set_names(r$smoothed$level, iso(r$smoothed$date))
    both <- intersect(names(hs), names(smoothed))
    live <- jumpiness(r$filtered$level)
    history <- jumpiness(r$smoothed$level)
    tibble(mae_all = mean_of(abs(resid$resid)), mae_focus = if (nrow(focus)) mean_of(abs(focus$resid)) else NaN,
           lj = live[1], lr = live[2], hj = history[1], hr = history[2],
           gap = mean_of(map_dbl(both, ~ abs(smoothed[[.x]] - hs[[.x]][[k]]))))
  })
  per_party %>%
    summarise(mae_all = mean_of(mae_all), mae_focus = mean_of(mae_focus),
              live_change_per_day = mean_of(lj), live_reversals_per_100d = mean_of(lr),
              history_change_per_day = mean_of(hj), history_reversals_per_100d = mean_of(hr),
              history_gap_to_hindsight = mean_of(gap))
}

run_v03 <- function(name, polls) {
  cfg <- SETS[[name]]
  start <- cfg$start
  end <- if (is.null(cfg$end)) max(polls$published) else cfg$end
  fa <- cfg$focus[1]; fb <- cfg$focus[2]
  cat(sprintf("\n=== %s (%d polls); focus %s\n", name, nrow(polls), cfg$label))
  fl_h <- momentum_flags(polls, start - 30, end)
  fl_r <- raw_flags(polls, start - 30, end)
  days <- seq(start, end, by = "day")
  hs <- compact(map(set_names(as.list(days), iso(days)), ~ hindsight(polls, .x)))

  cat(sprintf("  %-15s %8s %9s | live: %7s %8s | history: %7s %8s %15s\n", "variant", "MAE all", "MAE focus",
              "chg/day", "rev/100d", "chg/day", "rev/100d", "gap v hindsight"))
  scores <- imap_dfr(VARIANTS, function(kw, v) {
    row <- score_variant(polls, kw, start, end, fa, fb, fl_h, hs)
    cat(sprintf("  %-15s %8.3f %9.3f | %6s%7.3f %8.1f | %9s%7.3f %8.1f %15.2f\n", v, row$mae_all, row$mae_focus, "",
                row$live_change_per_day, row$live_reversals_per_100d, "", row$history_change_per_day,
                row$history_reversals_per_100d, row$history_gap_to_hindsight))
    tibble(dataset = name, variant = v, row %>% mutate(across(everything(), ~ round_to(.x, 3))))
  })

  cat("  momentum flag in focus window (first / days on / times it switched off):\n")
  flags <- map_dfr(c("LAB", "CON", "REF"), function(k) {
    r1 <- flag_stats(fl_r, fa, fb, k); h1 <- flag_stats(fl_h, fa, fb, k)
    cat(sprintf("    %s: raw %s / %d / %d   hysteresis %s / %d / %d\n", k, coalesce(r1$first, "-"), r1$days,
                r1$switches, coalesce(h1$first, "-"), h1$days, h1$switches))
    tibble(dataset = name, party = k, raw_first = r1$first, raw_days = r1$days, raw_switch_offs = r1$switches,
           hyst_first = h1$first, hyst_days = h1$days, hyst_switch_offs = h1$switches)
  })
  whole <- function(fl) map_dfr(MAIN, ~ as_tibble(flag_stats(fl, start, end, .x)))
  wr <- whole(fl_r); wh <- whole(fl_h)
  cat(sprintf("  whole period, all parties: raw %d flag-days, %d switch-offs; hysteresis %d flag-days, %d switch-offs\n",
              sum(wr$days), sum(wr$switches), sum(wh$days), sum(wh$switches)))
  list(scores = scores, flags = flags)
}

main_v03 <- function() {
  results <- imap(test_sets(), ~ run_v03(.y, .x))
  save_csv(map_dfr(results, "scores"), outp("replay_v03_scores.csv"))
  save_csv(map_dfr(results, "flags"), outp("replay_v03_flags.csv"))
}

if (sys.nframe() == 0) main_v03()
