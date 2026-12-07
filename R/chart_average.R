# Chart the published average with every included poll behind it.
#
#   Rscript R/chart_average.R      # writes outputs/chart_average.png

source("R/common.R")
suppressPackageStartupMessages(library(ggplot2))
invisible(Sys.setlocale("LC_TIME", "C"))   # English month names

P <- tibble(code = c("LAB", "CON", "REF", "LD", "GRN"),
            name = c("Labour", "Conservative", "Reform UK", "Lib Dem", "Green"),
            col = c("#E4003B", "#4093B2", "#12B6CF", "#FAA61A", "#02A95B"))
FROM <- as.Date("2024-08-09")   # first post-election poll (BMG)

avg <- read_chr(outp("average_daily.csv")) %>%
  filter(party %in% P$code, date >= iso(FROM)) %>%
  mutate(date = as.Date(date), share = num(share), sd = num(sd))
inp <- read_chr(outp("average_inputs.csv")) %>%
  filter(included == "True", fieldwork_end >= iso(FROM))
last <- max(avg$date)

pts <- inp %>%
  transmute(date = as.Date(fieldwork_end), across(all_of(P$code), num)) %>%
  pivot_longer(-date, names_to = "party", values_to = "share") %>%
  arrange(match(party, P$code))
# end labels, kept at least 1.4 points apart
ends <- avg %>%
  slice_tail(n = 1, by = party) %>%
  left_join(P %>% select(party = code, name), by = "party") %>%
  arrange(desc(share)) %>%
  mutate(label_y = accumulate(share, ~ if (.x - .y < 1.4) .x - 1.4 else .y),
         label = sprintf("%s %.0f", name, share))
cols <- set_names(P$col, P$code)
quarters <- seq(as.Date("2024-10-01"), last + 75, by = "3 months")

g <- ggplot() +
  annotate("rect", xmin = as.Date("2026-07-01"), xmax = as.Date("2026-07-31"), ymin = -Inf, ymax = Inf,
           fill = "#999999", alpha = 0.08) +
  annotate("text", x = as.Date("2026-07-03"), y = 34.5, label = "Burnham takes over (July)", hjust = 0,
           size = 8.5 / .pt, colour = "#666666") +
  geom_point(data = pts, aes(date, share, colour = party), size = 1.2, alpha = 0.3, stroke = 0) +
  geom_ribbon(data = avg, aes(date, ymin = share - 1.96 * sd, ymax = share + 1.96 * sd, fill = party), alpha = 0.05) +
  geom_line(data = avg, aes(date, share, colour = party), linewidth = 0.9, lineend = "round") +
  geom_point(data = ends, aes(date, share, fill = party), shape = 21, colour = "white", size = 2.6, stroke = 0.8) +
  geom_text(data = ends, aes(date + 4, label_y, label = label), hjust = 0, size = 10 / .pt, colour = "#333333") +
  scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
  scale_y_continuous(limits = c(0, 36), breaks = seq(0, 35, 5), labels = ~ str_c(.x, "%"), expand = c(0, 0)) +
  scale_x_date(limits = c(FROM, last + 20), breaks = quarters, date_labels = "%b %Y", expand = c(0, 0)) +
  labs(x = NULL, y = NULL,
       title = sprintf("Westminster voting intention: Times poll average and every poll, Aug 2024 to %s", format(last, "%b %Y")),
       caption = sprintf(paste("Kalman filter with house effects; history smoothed with later polls, dot = live estimate;",
                               "shaded = 95%% band. %d polls from 10 firms, read from each pollster's own tables."), nrow(inp))) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e5e5e5", linewidth = 0.4),
        axis.text = element_text(colour = "#555555", size = 9),
        plot.title = element_text(colour = "#222222", size = 12, hjust = 0), plot.title.position = "plot",
        plot.caption = element_text(colour = "#666666", size = 8.5, hjust = 0), plot.caption.position = "plot",
        axis.line.x = element_line(colour = "#222222", linewidth = 0.4),
        plot.margin = margin(8, 110, 6, 8), plot.background = element_rect(fill = "white", colour = NA))
ggsave(outp("chart_average.png"), g, width = 12, height = 6.2, dpi = 150, bg = "white")
cat(outp("chart_average.png"), "\n")
