# Test sets: GB Westminster polls before the 2015, 2017, 2019 and 2024 elections, from Wikipedia.
#
#     Rscript R/testdata.R                      # fetch today's pages, write testdata/wiki_ge{year}_polls.csv
#     Rscript R/testdata.R --asof 2026-11-14    # rebuild from the pages archived on that day
#
# Used only to test averaging methods (how fast each registers the June 2024 narrowing). Not
# tracker data: no tables, no question wording. Source: Wikipedia, 'Opinion polling for the YEAR
# United Kingdom general election' pages (CC BY-SA 4.0), fetched page archived in data/raw.
# Wikipedia gives fieldwork dates only, so publication is assumed to be fieldwork end + 1 day.
# The table reading copies pandas.read_html (the original Python), so the files rebuild identically.

source("R/common.R")
source("R/scrape.R")
suppressPackageStartupMessages(library(xml2))

ELECTIONS <- list(
  "2024" = list(start = "2023-07-01", right = c(Ref = "REF")),
  "2019" = list(start = "2019-01-01", right = c(Brx = "REF", UKIP = "OTH")),
  "2017" = list(start = "2016-09-01", right = c(UKIP = "REF")),
  "2015" = list(start = "2014-09-01", right = c(UKIP = "REF")))
BASE <- c(Con = "CON", Lab = "LAB", LD = "LD", SNP = "SNP", Grn = "GRN", PC = "PC", Others = "OTH", Chg = "OTH")
OUTDIR <- file.path(REPO, "testdata")
SHARES <- c("CON", "LAB", "LD", "SNP", "GRN", "REF", "PC", "OTH")

wiki_url <- function(year) sprintf("https://en.wikipedia.org/wiki/Opinion_polling_for_the_%s_United_Kingdom_general_election", year)

# ---------------------------------------------------------------- pandas.read_html, as far as needed

PY_SPACE <- "[\\s\u001c-\u001f\u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]"   # Python str whitespace
py_strip <- function(s) gsub(sprintf("^%s+|%s+$", PY_SPACE, PY_SPACE), "", s, perl = TRUE)
# pandas _remove_whitespace: strip, then runs of newlines or 2+ spaces -> one space
cell_text <- function(node) gsub(sprintf("[\\r\\n]+|%s{2,}", PY_SPACE), " ", py_strip(xml_text(node)), perl = TRUE)
NA_STRINGS <- c("", "#N/A", "#N/A N/A", "#NA", "-1.#IND", "-1.#QNAN", "-NaN", "-nan", "1.#IND", "1.#QNAN",
                "<NA>", "N/A", "NA", "NULL", "NaN", "None", "n/a", "nan", "null")
NUM_RX <- "^[\\-\\+]?([0-9]+,|[0-9])*(\\.[0-9]*)?([0-9]?(E|e)\\-?[0-9]+)?$"
FLOAT_RX <- "^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$"

# rows of a section -> text rows, rowspan/colspan copied as pandas does
expand_rows <- function(trs) {
  out <- list(); rem <- list()                       # remainder: list of (index, text, rows left)
  for (tr in trs) {
    texts <- character(0); nxt <- list(); index <- 0
    for (td in xml_find_all(tr, "./td|./th")) {
      while (length(rem) && rem[[1]]$i <= index) {
        p <- rem[[1]]; rem <- rem[-1]
        texts <- c(texts, p$text)
        if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
        index <- index + 1
      }
      text <- cell_text(td)
      rs <- suppressWarnings(as.integer(xml_attr(td, "rowspan"))); if (is.na(rs)) rs <- 1
      cs <- suppressWarnings(as.integer(xml_attr(td, "colspan"))); if (is.na(cs)) cs <- 1
      for (k in seq_len(cs)) {
        texts <- c(texts, text)
        if (rs > 1) nxt[[length(nxt) + 1]] <- list(i = index, text = text, n = rs - 1)
        index <- index + 1
      }
    }
    for (p in rem) {
      texts <- c(texts, p$text)
      if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
    }
    out[[length(out) + 1]] <- texts; rem <- nxt
  }
  while (length(rem)) {
    texts <- character(0); nxt <- list()
    for (p in rem) {
      texts <- c(texts, p$text)
      if (p$n > 1) nxt[[length(nxt) + 1]] <- list(i = p$i, text = p$text, n = p$n - 1)
    }
    out[[length(out) + 1]] <- texts; rem <- nxt
  }
  out
}

# a table -> list(cols = level-0 header names, data = character matrix as str() of each pandas
# value, so missing is "nan" and float columns print as "2003.0"), or NULL without a header
read_table <- function(tab) {
  body <- c(xml_find_all(tab, ".//tbody//tr"), xml_find_all(tab, "./tr"))
  all_th <- function(tr) all(xml_name(xml_find_all(tr, "./td|./th")) == "th")
  nh <- 0
  while (nh < length(body) && all_th(body[[nh + 1]])) nh <- nh + 1
  if (nh == 0) return(NULL)
  head <- expand_rows(body[seq_len(nh)])
  rows <- expand_rows(body[-seq_len(nh)])
  rows <- rows[vapply(rows, function(r) length(r) > 1 || (length(r) == 1 && nzchar(py_strip(r))), TRUE)]
  width <- max(lengths(c(head, rows)))
  pad <- function(r) c(r, rep("", width - length(r)))
  keep_head <- which(vapply(head, function(r) any(nzchar(r)), TRUE))
  cols <- pad(head[[keep_head[1]]])
  if (!length(rows)) return(list(cols = cols, data = matrix("", 0, width)))
  m <- do.call(rbind, lapply(rows, pad))
  # thousands separators come out of anything that looks like a number
  hit <- grepl(",", m, fixed = TRUE) & grepl(NUM_RX, py_strip(m), perl = TRUE)
  m[hit] <- gsub(",", "", m[hit], fixed = TRUE)
  for (j in seq_len(width)) {
    v <- m[, j]; na <- v %in% NA_STRINGS
    if (any(!na) && all(grepl(FLOAT_RX, v[!na], perl = TRUE))) {
      x <- suppressWarnings(as.numeric(v))
      if (!any(na) && all(!grepl("[.eE]", v))) v <- format(x, scientific = FALSE, trim = TRUE)
      else v <- pyfloat(x)
    } else v[na] <- "nan"
    m[, j] <- v
  }
  list(cols = cols, data = m)
}

read_html_tables <- function(path) {
  html <- readChar(path, file.size(path), useBytes = TRUE)
  html <- gsub("(<br\\b[^>]*>)", "\\1\n", html, perl = TRUE, ignore.case = TRUE)   # pandas: <br> -> newline
  doc <- read_html(charToRaw(html), encoding = "UTF-8")
  tabs <- xml_find_all(doc, "//table")
  tabs <- tabs[!grepl("display:none", gsub(" ", "", xml_attr(tabs, "style", default = "")), fixed = TRUE)]
  for (t in tabs) {
    xml_remove(xml_find_all(t, ".//style"))
    for (e in xml_find_all(t, ".//*[@style]"))
      if (grepl("display:none", gsub(" ", "", xml_attr(e, "style")), fixed = TRUE)) xml_remove(e)
  }
  lapply(tabs, read_table)
}

# ---------------------------------------------------------------- build

pct_of <- function(v) {
  m <- regmatches(v, regexec("^\\s*(\\d+(?:\\.\\d+)?)\\s*%", v, perl = TRUE))
  vapply(m, function(x) if (length(x)) as.numeric(x[2]) else NA_real_, 0)
}
dates_of <- function(s, year) {
  s <- gsub("\u2014", "-", gsub("\u2013", "-", gsub("\\[.*?\\]", "", s, perl = TRUE)))
  tryCatch(parse_fieldwork(s, default_year = year), error = function(e) NULL)
}

build <- function(year, asof) {
  cfg <- ELECTIONS[[as.character(year)]]
  url <- wiki_url(year)
  row <- archive("wikipedia_testset", paste0(url, "#asof=", asof),
                 filename = sprintf("wiki_ge%s_%s.html", year, asof), fetch_url = url)
  tabs <- Filter(Negate(is.null), read_html_tables(file.path(REPO, row$path)))
  is_pcol <- function(c) grepl("ollster", c, fixed = TRUE) | grepl("organisation", c, fixed = TRUE)
  polls <- Filter(function(t) all(c("Lab", "Con") %in% t$cols) && any(is_pcol(t$cols)) && nrow(t$data) > 100, tabs)
  mapping <- c(BASE[setdiff(names(BASE), names(cfg$right))], cfg$right)
  mapping <- mapping[unique(c(names(BASE), names(cfg$right)))]      # dict order: BASE keys, then new ones
  start <- as.Date(cfg$start)
  out <- list()
  for (i in seq_len(min(3, length(polls)))) {
    t <- polls[[i]]; cols <- t$cols; d <- t$data
    tyear <- as.integer(year) - (i - 1)              # tables run newest year first
    get <- function(r, col, default = "") { j <- match(col, cols); if (is.na(j)) default else d[r, j] }
    pcol <- cols[is_pcol(cols)][1]
    for (r in seq_len(nrow(d))) {
      raw <- py_strip(gsub("\\[.*?\\]|\\s*Archived .*$", "", get(r, pcol), perl = TRUE))
      if (!nzchar(raw) || raw == "nan" || grepl("election", tolower(raw), fixed = TRUE) || grepl("MRP", raw, fixed = TRUE)) next
      if ("Area" %in% cols && !(get(r, "Area") %in% c("GB", "UK"))) next
      if ("Client" %in% cols) { pollster <- raw; client <- get(r, "Client") }
      else {
        k <- regexpr("/", raw, fixed = TRUE)
        if (k > 0) { pollster <- substr(raw, 1, k - 1); client <- substr(raw, k + 1, nchar(raw)) }
        else { pollster <- raw; client <- "" }
      }
      sh <- list()
      for (col in names(mapping)) if (col %in% cols) {
        code <- mapping[[col]]; v <- pct_of(get(r, col))
        sh[[code]] <- (if (is.null(sh[[code]])) 0 else sh[[code]]) + (if (is.na(v)) 0 else v)
      }
      if (is.null(sh$LAB) || sh$LAB == 0 || is.null(sh$CON) || sh$CON == 0) next
      dd <- dates_of(d[r, 1], tyear)
      if (is.null(dd)) next
      e <- dd$end
      if (e < start || as.integer(format(e, "%Y")) > as.integer(year)) next
      n <- gsub("\\D", "", get(r, "Sample size"), perl = TRUE)
      firm <- gsub("[^a-z0-9]+", "", tolower(pollster))
      out[[length(out) + 1]] <- c(list(poll_id = paste0(firm, "-", iso(e)), pollster_id = firm,
                                       pollster = py_strip(pollster), client = py_strip(client),
                                       sample_size = if (nzchar(n)) substr(n, 1, 6) else NA_character_,
                                       fieldwork_start = iso(dd$start), fieldwork_end = iso(e),
                                       published_assumed = iso(e + 1)),
                                  lapply(setNames(SHARES, SHARES), function(k) if (is.null(sh[[k]])) 0 else sh[[k]]))
    }
  }
  df <- rbindlist(out)
  setDF(df)
  df <- df[order(df$fieldwork_end, df$pollster_id, method = "radix"), ]
  key <- paste(df$pollster_id, df$fieldwork_end, pyfloat(df$LAB), pyfloat(df$CON))
  df <- df[!duplicated(key), ]
  for (i in seq_len(nrow(df))) {                     # repeat ids get -b
    while (df$poll_id[i] %in% df$poll_id[seq_len(i - 1)]) df$poll_id[i] <- paste0(df$poll_id[i], "-b")
  }
  dir.create(OUTDIR, showWarnings = FALSE)
  path <- file.path(OUTDIR, sprintf("wiki_ge%s_polls.csv", year))
  write_pycsv(df, path)
  cat(sprintf("GE%s: %d polls, %d pollsters, %s to %s\n", year, nrow(df), length(unique(df$pollster_id)),
              df$fieldwork_end[1], df$fieldwork_end[nrow(df)]))
  path
}

main <- function() {
  args <- commandArgs(TRUE)
  asof <- if ("--asof" %in% args) args[match("--asof", args) + 1] else iso(Sys.Date())
  for (y in names(ELECTIONS)) build(y, asof)
  write_text(paste0(
    "# Test data\n\nGB/UK Westminster polls before the 2015, 2017, 2019 and 2024 general elections, from ",
    "Wikipedia's 'Opinion polling for the YEAR United Kingdom general election' pages (CC BY-SA 4.0). ",
    "Used only to test averaging methods (how fast each registers late-campaign shifts). MRPs and ",
    "sub-national polls are excluded. Publication date is assumed to be fieldwork end + 1 day. The ",
    "populist-right column is UKIP (2015, 2017), the Brexit Party (2019) and Reform UK (2024), stored ",
    "as REF; in 2019 UKIP goes to OTH. Built by `Rscript R/testdata.R`.\n"), file.path(OUTDIR, "README.md"))
}

if (sys.nframe() == 0) main()
