# Build the standalone pages (for an iframe or a preview) from the paste-in blocks, and check every block is
# ASCII-only (non-ASCII garbles on pages served without a charset; write special characters as HTML entities or
# JS \u escapes).
#
#   Rscript R/build_widget.R
#
#   widget/poll_tracker_block.html   -> widget/index.html          (headline tracker)
#   widget/demographics_block.html   -> widget/demographics.html   (how different groups would vote)
#   widget/flows_block.html          -> widget/flows.html          (where 2024 voters have gone)
#   widget/leans_block.html          -> widget/leans.html          (how each pollster leans)
#   widget/undecided_block.html      -> widget/undecided.html      (undecided voters)

source("R/common.R")

W <- file.path(REPO, "widget")
PAGES <- list(
  "poll_tracker_block.html" = c("index.html", "The Times poll tracker"),
  "demographics_block.html" = c("demographics.html", "How different groups would vote"),
  "flows_block.html" = c("flows.html", "Where 2024 voters have gone"),
  "leans_block.html" = c("leans.html", "How each pollster leans"),
  "undecided_block.html" = c("undecided.html", "Undecided voters"))

for (src in names(PAGES)) {
  f <- file.path(W, src)
  if (!file.exists(f)) next
  raw <- readBin(f, "raw", file.info(f)$size)
  if (any(raw > as.raw(127))) {
    lines <- strsplit(rawToChar(raw), "\n", fixed = TRUE)[[1]]
    bad <- which(vapply(lines, function(l) any(charToRaw(l) > as.raw(127)), TRUE))
    stop(src, ": non-ASCII characters on line(s) ", paste(head(bad, 10), collapse = ", "))
  }
  block <- rawToChar(raw)
  dest <- PAGES[[src]][1]; title <- PAGES[[src]][2]
  page <- paste0("<!doctype html>\n<html lang=\"en-GB\">\n<head>\n<meta charset=\"utf-8\">\n",
                 "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<title>", title, "</title>\n",
                 "<style>body{margin:0;padding:16px;background:#fff}</style>\n</head>\n<body>\n", block, "\n</body>\n</html>\n")
  write_text(page, file.path(W, dest))
  cat(sprintf("widget/%s built from %s; ASCII-only\n", dest, src))
}
