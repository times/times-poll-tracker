# Console summary printed at the end of ./update.sh.
#
#     Rscript R/summary.R --count   # number of polls in outputs/headlines_wide.csv
#     Rscript R/summary.R           # today's average, the five latest polls and any "moving" notes

suppressPackageStartupMessages(library(tidyverse))
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))

if ("--count" %in% commandArgs(TRUE)) {
  read_csv("outputs/headlines_wide.csv", col_types = cols(.default = col_character())) %>% nrow() %>% cat("\n", sep = "")
  quit(save = "no")
}
w <- jsonlite::fromJSON("outputs/widget.json", simplifyVector = FALSE)
cat("   Average on ", w$latest_date, ": ", str_c(map_chr(w$parties, ~ str_c(.x$name, " ", .x$share)), collapse = ", "),
    "\n", sep = "")
w$polls %>%
  head(5) %>%
  walk(~ with(.x$shares, cat(sprintf("   %s (%s): Lab %s, Con %s, Ref %s, LD %s, Grn %s\n", .x$pollster,
                                     .x$fieldwork_end, LAB, CON, REF, LD, GRN))))
walk(w$moving, ~ cat("   Moving: ", .x$sentence, "\n", sep = ""))
