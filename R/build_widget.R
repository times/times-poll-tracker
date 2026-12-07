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

build_page <- function(page, src) {
  f <- file.path(W, src)
  if (!file.exists(f)) return(invisible())
  raw <- read_file_raw(f)
  if (any(raw > as.raw(127))) {
    bad <- str_split_1(rawToChar(raw), "\n") %>%
      map_lgl(~ any(charToRaw(.x) > as.raw(127))) %>%
      which()
    stop(src, ": non-ASCII characters on line(s) ", str_c(head(bad, 10), collapse = ", "))
  }
  str_c("<!doctype html>\n<html lang=\"en-GB\">\n<head>\n<meta charset=\"utf-8\">\n",
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<title>", page[2], "</title>\n",
        "<style>body{margin:0;padding:16px;background:#fff}</style>\n</head>\n<body>\n", rawToChar(raw), "\n</body>\n</html>\n") %>%
    write_text(file.path(W, page[1]))
  cat(sprintf("widget/%s built from %s; ASCII-only\n", page[1], src))
}

iwalk(PAGES, build_page)
