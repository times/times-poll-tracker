# Console summary printed at the end of ./update.sh.
#
#     Rscript R/summary.R --count   # number of polls in outputs/headlines_wide.csv
#     Rscript R/summary.R           # today's average, the five latest polls and any "moving" notes

invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))
args <- commandArgs(TRUE)
if ("--count" %in% args) {
  cat(nrow(read.csv("outputs/headlines_wide.csv", colClasses = "character", check.names = FALSE)), "\n", sep = "")
  quit(save = "no")
}
w <- jsonlite::fromJSON("outputs/widget.json", simplifyVector = FALSE)
cat("   Average on ", w$latest_date, ": ",
    paste(vapply(w$parties, function(p) paste(p$name, p$share), ""), collapse = ", "), "\n", sep = "")
for (p in head(w$polls, 5)) {
  s <- p$shares
  cat(sprintf("   %s (%s): Lab %s, Con %s, Ref %s, LD %s, Grn %s\n", p$pollster, p$fieldwork_end,
              s$LAB, s$CON, s$REF, s$LD, s$GRN))
}
for (m in w$moving) cat("   Moving: ", m$sentence, "\n", sep = "")
