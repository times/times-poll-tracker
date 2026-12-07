# Momentum check, live: are polls moving against each pollster's own previous poll?
#
#   Rscript R/momentum.R                    # as of the latest poll (or today, if earlier)
#   Rscript R/momentum.R --date 2026-07-20
#
# Writes outputs/momentum_latest.json (for the widget) and outputs/momentum_daily.csv (the history).
# Method in R/methods.R (momentum) and notes/average_method.md.

source("R/common.R")
source("R/methods.R")

PHRASE <- c(LAB = "Labour", CON = "the Conservatives", REF = "Reform UK", LD = "the Lib Dems", GRN = "the Greens")

sentence <- function(k, m) {
  if (!m$n_polls) return(NULL)
  up <- m$mean_change > 0
  name <- str_c(str_to_upper(str_sub(PHRASE[[k]], 1, 1)), str_sub(PHRASE[[k]], 2))
  sprintf("%s %s in %d of the last %d polls compared with each pollster's previous poll (average %+.1f points)",
          name, if (up) "up" else "down", if (up) m$up else m$down, m$n_polls, m$mean_change)
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  polls <- with_prev(load_tracker())
  day <- if (length(args) >= 2 && args[1] == "--date") as.Date(args[2]) else min(Sys.Date(), max(polls$published))
  m <- momentum(polls, day)
  # flag state with hysteresis: switches on when the check fires, off only once the evidence has clearly gone
  # (p > 0.2, mean change < 0.5 or a reversal). The state for `day` uses polls up to `day`.
  hist <- momentum_flags(polls, as.Date("2024-07-12"), day + 1)
  state <- hist[iso(day + 1), ]

  parties <- map(set_names(MAIN), function(k) {
    x <- m[[k]]
    on <- state[[k]] != 0
    list(n_polls = x$n_polls, up = x$up, down = x$down, same = x$same,
         mean_change = round_to(x$mean_change, 3), p = round_to(x$p, 3), flag = x$flag,
         firms = as.list(x$firms), flag_on = on, sentence = if (on) sentence(k, x) else NULL)
  })
  list(as_of = iso(day), lookback_days = 7L, parties = parties) %>%
    save_json(outp("momentum_latest.json"), indent = 1, ascii = TRUE)

  days <- as.Date(rownames(hist))
  days[days <= day] %>%
    as.list() %>%
    map_dfr(function(d) {
      mm <- momentum(polls, d)
      tibble(date = iso(d), party = MAIN,
             n_polls = map_int(mm[MAIN], "n_polls"), up = map_int(mm[MAIN], "up"), down = map_int(mm[MAIN], "down"),
             mean_change = round_to(map_dbl(mm[MAIN], "mean_change"), 2), p = round_to(map_dbl(mm[MAIN], "p"), 4),
             fires = map_lgl(mm[MAIN], "flag"), flag_on = hist[iso(d + 1), MAIN] != 0)
    }) %>%
    save_csv(outp("momentum_daily.csv"))

  cat(sprintf("Momentum as of %s (polls published in the previous 7 days v each firm's previous poll):\n", iso(day)))
  walk(MAIN, function(k) {
    x <- m[[k]]
    cat(sprintf("  %-4s %2d up %2d down %2d same  mean %+5.1f  p=%.3f  %s\n", k, x$up, x$down, x$same, x$mean_change,
                x$p, if (state[[k]] != 0) str_c("FLAG ON: ", parties[[k]]$sentence) else ""))
  })
}

if (sys.nframe() == 0) main()
