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
  name <- PHRASE[[k]]
  name <- paste0(toupper(substr(name, 1, 1)), substr(name, 2, nchar(name)))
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
  parties <- list()
  for (k in MAIN) {
    x <- m[[k]]
    parties[[k]] <- list(n_polls = x$n_polls, up = x$up, down = x$down, same = x$same,
                         mean_change = pyround(x$mean_change, 3), p = pyround(x$p, 3), flag = x$flag,
                         firms = as.list(x$firms), flag_on = state[[k]] != 0,
                         sentence = if (state[[k]] != 0) sentence(k, x) else NULL)
  }
  latest <- list(as_of = iso(day), lookback_days = 7L, parties = parties)
  write_json_py(latest, outp("momentum_latest.json"), indent = 1, ascii = TRUE)
  days <- as.Date(rownames(hist))
  days <- days[days <= day]
  rows <- vector("list", length(days))
  for (t in seq_along(days)) {
    d <- days[t]
    mm <- momentum(polls, d)
    nxt <- hist[iso(d + 1), ]
    rows[[t]] <- data.frame(
      date = iso(d), party = MAIN,
      n_polls = vapply(MAIN, function(k) as.integer(mm[[k]]$n_polls), 0L),
      up = vapply(MAIN, function(k) mm[[k]]$up, 0L), down = vapply(MAIN, function(k) mm[[k]]$down, 0L),
      mean_change = pyround(vapply(MAIN, function(k) mm[[k]]$mean_change, 0), 2),
      p = pyround(vapply(MAIN, function(k) mm[[k]]$p, 0), 4),
      fires = vapply(MAIN, function(k) mm[[k]]$flag, TRUE), flag_on = nxt != 0, stringsAsFactors = FALSE)
  }
  write_pycsv(do.call(rbind, rows), outp("momentum_daily.csv"))
  cat(sprintf("Momentum as of %s (polls published in the previous 7 days v each firm's previous poll):\n", iso(day)))
  for (k in MAIN) {
    x <- m[[k]]
    cat(sprintf("  %-4s %2d up %2d down %2d same  mean %+5.1f  p=%.3f  %s\n", k, x$up, x$down, x$same, x$mean_change,
                x$p, if (state[[k]] != 0) paste0("FLAG ON: ", parties[[k]]$sentence) else ""))
  }
}

if (sys.nframe() == 0) main()
