# Replay chart: Labour as each method saw it in real time v the hindsight line, four campaigns.
#
#     Rscript R/chart_replay.R    # needs outputs/replay_daily.csv and replay_momentum_flags.csv

source("R/common.R")
suppressPackageStartupMessages(library(ggplot2))
invisible(Sys.setlocale("LC_TIME", "C"))

PANELS <- data.frame(
  dataset = c("ge2017", "ge2019", "ge2024", "live"),
  title = c("2017: Labour surge", "2019: Labour recovery", "2024: Labour slips", "2026: Burnham takes over"),
  from = as.Date(c("2017-04-10", "2019-10-20", "2024-05-15", "2026-06-15")),
  to = as.Date(c("2017-06-07", "2019-12-11", "2024-07-03", "2026-09-15")))
STYLE <- data.frame(
  method = c("hindsight", "window_avg (v0.1)", "kalman_fast"),
  label = c("Hindsight (uses later polls)", "Old average (v0.1)", "New average (Kalman)"),
  colour = c("#999999", "#E89AA8", "#E4003B"),
  linetype = c("42", "solid", "solid"),
  width = c(1.6, 2.0, 2.4) * 0.5)

main <- function() {
  rows <- read_chr(outp("replay_daily.csv"))
  flags <- read_chr(outp("replay_momentum_flags.csv"))
  lines <- list(); marks <- list()
  for (k in seq_len(nrow(PANELS))) {
    p <- PANELS[k, ]
    r <- rows[rows$dataset == p$dataset & rows$method %in% STYLE$method &
                as.Date(rows$date) >= p$from & as.Date(rows$date) <= p$to, ]
    lines[[k]] <- data.frame(panel = p$title, method = r$method, date = as.Date(r$date), LAB = num(r$LAB))
    f <- sort(flags$date[flags$dataset == p$dataset & flags$party == "LAB" &
                           as.Date(flags$date) >= p$from & as.Date(flags$date) <= p$to])
    if (length(f)) marks[[k]] <- data.frame(panel = p$title, date = as.Date(f[1]))
  }
  lines <- do.call(rbind, lines)
  lines$panel <- factor(lines$panel, PANELS$title)
  lines$method <- factor(lines$method, STYLE$method, STYLE$label)
  marks <- do.call(rbind, marks)
  if (!is.null(marks)) marks$panel <- factor(marks$panel, PANELS$title)

  g <- ggplot(lines, aes(date, LAB, colour = method, linetype = method, linewidth = method)) +
    geom_line() +
    scale_colour_manual(values = setNames(STYLE$colour, STYLE$label), name = NULL) +
    scale_linetype_manual(values = setNames(STYLE$linetype, STYLE$label), name = NULL) +
    scale_linewidth_manual(values = setNames(STYLE$width, STYLE$label), name = NULL) +
    scale_y_continuous(labels = function(x) sprintf("%.0f%%", x),
                       breaks = function(l) { b <- if (diff(l) > 6) 2 else 1; seq(b * ceiling(l[1] / b), l[2], by = b) }) +
    scale_x_date(date_labels = "%e %b") +
    facet_wrap(~panel, ncol = 2, scales = "free") +
    labs(x = NULL, y = NULL,
         title = "Labour share as each method showed it at the time, v hindsight",
         caption = paste(
           "Replay using only polls published by each day (Wikipedia poll lists for 2017-2024, publication assumed",
           "fieldwork end + 1 day; the tracker's own data for 2026).\nMomentum flag: Labour moved the same way",
           "against each firm's previous poll in most polls of the past 7 days.")) +
    theme_minimal(base_size = 10) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = "#e5e5e5", linewidth = 0.4),
          axis.line.x = element_line(colour = "#555555", linewidth = 0.3),
          axis.text = element_text(colour = "#555555", size = 8.5),
          strip.text = element_text(hjust = 0, size = 11, colour = "#222222"),
          plot.title = element_text(size = 12.5, colour = "#222222"),
          plot.title.position = "plot", plot.caption.position = "plot",
          plot.caption = element_text(hjust = 0, size = 7.5, colour = "#666666"),
          legend.position = "top", legend.justification = "left",
          legend.key.width = unit(24, "pt"))
  if (!is.null(marks))
    g <- g + geom_vline(data = marks, aes(xintercept = date), colour = "#333333", linewidth = 0.4,
                        linetype = "dotted") +
      geom_text(data = marks, aes(x = date, y = Inf, label = " momentum flag"), hjust = 0, vjust = 1.2,
                size = 8 / .pt, colour = "#333333", inherit.aes = FALSE)
  path <- outp("chart_replay.png")
  ggsave(path, g, width = 12, height = 7.5, dpi = 150, bg = "white")
  cat(path, "\n", sep = "")
}

if (sys.nframe() == 0) main()
