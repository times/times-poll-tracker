# Shared plumbing for the poll scrapers: polite HTTP, raw-file archive, date parsing, party and
# crossbreak codes. Port of tracker/common.py; sourced after R/common.R.

suppressPackageStartupMessages({ library(httr2) })

DATA <- file.path(REPO, "data")                   # local only (gitignored): raw downloads, per-poll JSON
RAW <- file.path(DATA, "raw")
EXTRACTED <- Sys.getenv("TRACKER_EXTRACTED", file.path(DATA, "extracted"))   # override for testing
MANIFEST <- file.path(RAW, "manifest.csv")
UA <- "Mozilla/5.0 (compatible; poll-tracker/0.1)"
DELAY <- 1.0                                      # seconds between requests to the same site
.last_hit <- new.env()

# GET with a per-host delay and three tries; returns the httr2 response (raw body via resp_body_raw)
http_get <- function(url) {
  host <- strsplit(url, "/", fixed = TRUE)[[1]][3]
  last <- .last_hit[[host]]
  if (!is.null(last)) { wait <- DELAY - as.numeric(Sys.time() - last, units = "secs"); if (wait > 0) Sys.sleep(wait) }
  resp <- request(url) |> req_user_agent(UA) |> req_timeout(90) |>
    req_retry(max_tries = 3, backoff = function(i) 3 * i,
              is_transient = function(r) resp_status(r) >= 500) |>
    req_perform()
  .last_hit[[host]] <- Sys.time()
  resp
}

now_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S+00:00", tz = "UTC")

# ---------------------------------------------------------------- raw archive

MANIFEST_COLS <- c("pollster_id", "url", "source_page_url", "path", "sha256", "bytes", "fetched_at", "published_at")

load_manifest <- function() {
  if (!file.exists(MANIFEST)) return(NULL)
  m <- read_chr(MANIFEST)
  last <- m[!duplicated(m$url, fromLast = TRUE), ]   # as a Python dict by url: the last row wins,
  last[match(unique(m$url), last$url), ]             # in order of first appearance
}

# Download url once into data/raw/<pollster>/ and record it in the manifest. Returns the manifest
# row (a one-row data frame). Files already fetched are not downloaded again. For a file that changes
# at a fixed address, pass a dated key as `url` and the real address as `fetch_url`.
archive <- function(pollster_id, url, source_page_url = NULL, published_at = NULL, filename = NULL,
                    fetch_url = NULL) {
  man <- load_manifest()
  if (!is.null(man) && url %in% man$url) {
    row <- man[man$url == url, ]
    if (file.exists(file.path(REPO, row$path))) return(row)
  }
  body <- resp_body_raw(http_get(if (is.null(fetch_url)) url else fetch_url))
  name <- filename
  if (is.null(name)) {
    base <- tail(strsplit(sub("/+$", "", url), "/", fixed = TRUE)[[1]], 1)
    name <- gsub("[^A-Za-z0-9._-]", "_", base)
    up <- regmatches(url, regexec("/uploads/(\\d{4})/(\\d{2})/", url))[[1]]
    if (length(up)) name <- sprintf("%s-%s_%s", up[2], up[3], name)   # WordPress reuses basenames across months
  }
  dir.create(file.path(RAW, pollster_id), recursive = TRUE, showWarnings = FALSE)
  rel <- file.path("data", "raw", pollster_id, name)
  if (!is.null(man) && rel %in% man$path && !(url %in% man$url[man$path == rel])) {
    rel <- file.path("data", "raw", pollster_id,
                     paste0(substr(digest::digest(url, "sha1", serialize = FALSE), 1, 8), "_", name))
  }
  writeBin(body, file.path(REPO, rel))
  row <- data.frame(pollster_id = pollster_id, url = url, source_page_url = if (is.null(source_page_url)) "" else source_page_url,
                    path = rel, sha256 = digest::digest(body, "sha256", serialize = FALSE),
                    bytes = as.character(length(body)), fetched_at = now_iso(),
                    published_at = if (is.null(published_at)) "" else published_at, stringsAsFactors = FALSE)
  line <- paste0(paste(csv_quote(unlist(row)), collapse = ","), "\r\n")
  if (!file.exists(MANIFEST)) line <- paste0(paste(MANIFEST_COLS, collapse = ","), "\r\n", line)
  con <- file(MANIFEST, open = "ab"); writeBin(charToRaw(enc2utf8(line)), con); close(con)
  row
}

# ---------------------------------------------------------------- fuzzy month names (difflib)

# difflib.SequenceMatcher(None, a, b).ratio() for short strings (no junk heuristics)
seq_ratio <- function(a, b) {
  A <- strsplit(a, "")[[1]]; B <- strsplit(b, "")[[1]]
  matched <- function(alo, ahi, blo, bhi) {
    if (alo >= ahi || blo >= bhi) return(0)
    best <- 0; bi <- alo; bj <- blo
    for (i in alo:(ahi - 1)) for (j in blo:(bhi - 1)) {
      k <- 0
      while (i + k < ahi && j + k < bhi && A[i + k + 1] == B[j + k + 1]) k <- k + 1
      if (k > best) { best <- k; bi <- i; bj <- j }
    }
    if (best == 0) return(0)
    best + matched(alo, bi, blo, bj) + matched(bi + best, ahi, bj + best, bhi)
  }
  2 * matched(0, length(A), 0, length(B)) / (length(A) + length(B))
}

MONTHS <- setNames(1:12, c("january", "february", "march", "april", "may", "june", "july", "august",
                           "september", "october", "november", "december"))
MONTHS <- c(MONTHS, setNames(1:12, substr(names(MONTHS), 1, 3)), sept = 9L)

# month number for a word, tolerating typos ('Match 2026')
month_of <- function(word) {
  if (word %in% names(MONTHS)) return(MONTHS[[word]])
  if (nchar(word) >= 4) {
    cands <- names(MONTHS)[nchar(names(MONTHS)) > 3]
    r <- vapply(cands, function(c) seq_ratio(word, c), 0)
    ok <- which(r >= 0.75)
    if (length(ok)) {                                # difflib: highest ratio, ties to the larger string
      ok <- ok[order(-r[ok], -crank(cands)[ok])]
      return(MONTHS[[cands[ok[1]]]])
    }
  }
  NA_integer_
}

# ---------------------------------------------------------------- dates

# '6 - 9 November 2026', '31 October - 1 November 2026', '4th November 2026', '28th-29th October 2026'
# -> list(start, end) Dates; NULL when there are no dates
parse_fieldwork <- function(text, default_year = NA) {
  t <- tolower(gsub("—", "-", gsub("–", "-", text)))
  m <- gregexpr("(*UCP)\\b(\\d{1,2})(?:st|nd|rd|th)?\\b|\\b([a-z]{3,9})\\b|\\b(\\d{4})\\b", t, perl = TRUE)[[1]]
  if (m[1] == -1) return(NULL)
  st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
  cap <- function(k, g) if (ln[k, g] > 0) substr(t, st[k, g], st[k, g] + ln[k, g] - 1) else ""
  day <- integer(0); mon <- integer(0); yr <- integer(0)
  for (k in seq_along(m)) {
    d <- cap(k, 1); w <- cap(k, 2); y <- cap(k, 3)
    if (nzchar(d)) { day <- c(day, as.integer(d)); mon <- c(mon, NA); yr <- c(yr, NA) }
    else if (nzchar(w) && length(day) && !is.na(month_of(w))) mon[is.na(mon)] <- month_of(w)
    else if (nzchar(y) && length(day)) yr[is.na(yr)] <- as.integer(y)
  }
  keep <- !is.na(mon)
  if (!any(keep)) return(NULL)
  day <- day[keep]; mon <- mon[keep]; yr <- yr[keep]
  yr[is.na(yr)] <- default_year
  n <- length(day)
  s <- as.Date(sprintf("%04d-%02d-%02d", yr[1], mon[1], day[1]))
  e <- as.Date(sprintf("%04d-%02d-%02d", yr[n], mon[n], day[n]))
  if (is.na(s) || is.na(e)) stop(sprintf("bad date in %s", text))
  if (s > e && mon[1] == mon[n] && yr[1] == yr[n]) {        # 'Thursday 30th to Wednesday 5th November': month left off the start
    pm <- if (mon[1] == 1) c(yr[1] - 1, 12) else c(yr[1], mon[1] - 1)
    s <- as.Date(sprintf("%04d-%02d-%02d", pm[1], pm[2], day[1]))
  } else if (s > e) s <- as.Date(sprintf("%04d-%02d-%02d", yr[1] - 1, mon[1], day[1]))   # '30 December - 2 January 2027'
  list(start = s, end = e)
}

# ---------------------------------------------------------------- codes

PARTY_RULES <- list(
  c("restore britain", "RB"),
  c("^your party", "YP"),
  c("^reform|^ref\\b|^rfm$", "REF"),
  c("^conservative|^con\\b|^cons\\b|^conservatives$", "CON"),
  c("^labour|^lab\\b", "LAB"),
  c("^lib(eral)? ?dem|^liberal democrat|^ld$", "LD"),
  c("green|^grn$", "GRN"),
  c("scottish national|^snp", "SNP"),
  c("plaid|^pc$", "PC"),
  c("don.?t know|undecided|not sure|unsure|^dk$", "DK"),
  c("would not vote|wouldn.?t vote|will not vote|not vote|did not vote", "WNV"),
  c("refus|prefer not|pnts", "REFUSED"),
  c(paste0("other|another|independent|^oth$|ukip|uk independence|social democratic|workers party|",
           "alba|heritage|trade unionist|yorkshire|rejoin|^liberal$"), "OTH"))

party_code1 <- function(label) {
  if (is.null(label) || is.na(label)) return(NA_character_)
  s <- tolower(trimws(as.character(label)))
  for (r in PARTY_RULES) if (grepl(paste0("(*UCP)", r[1]), s, perl = TRUE)) return(r[2])
  NA_character_
}
party_code <- function(labels) vapply(labels, party_code1, "", USE.NAMES = FALSE)

# ---------------------------------------------------------------- spreadsheets
# A small xlsx reader that sees cells exactly as openpyxl (read_only, data_only) does, so the R scrapers
# parse the archived files exactly as the Python ones did. A worksheet comes back as three matrices:
#   type: "" empty, "s" text, "i" whole number, "f" decimal number, "b" logical, "d" date-time
#   str:  str() of the value as Python prints it (NA when empty)
#   num:  the value of numbers (NA otherwise)
# Numbers are parsed with jsonlite (the C library's strtod), because R's own parser can be one bit
# out on 17-digit decimals and that shows in the weighted counts.

suppressPackageStartupMessages(library(xml2))

DATE_BUILTIN <- c(14:22, 45:47)
is_date_format <- function(fmt) {
  fmt <- sub(";.*$", "", fmt)
  fmt <- gsub('".*?"|\\[(?!hh?\\]|mm?\\]|ss?\\])[^\\]]*\\]', "", fmt, perl = TRUE)
  grepl("(?<![_\\\\])[dmhysDMHYS]", fmt, perl = TRUE)
}
BUILTIN_CODES <- c("0" = "General", "1" = "0", "2" = "0.00", "3" = "#,##0", "4" = "#,##0.00", "9" = "0%",
                   "10" = "0.00%", "11" = "0.00E+00", "12" = "# ?/?", "13" = "# ??/??", "14" = "mm-dd-yy",
                   "15" = "d-mmm-yy", "16" = "d-mmm", "17" = "mmm-yy", "18" = "h:mm AM/PM", "19" = "h:mm:ss AM/PM",
                   "20" = "h:mm", "21" = "h:mm:ss", "22" = "m/d/yy h:mm", "45" = "mm:ss", "46" = "[h]:mm:ss",
                   "47" = "mmss.0", "48" = "##0.0E+0", "49" = "@")


# read an XML part and return a function that runs an XPath in its default namespace ("x:" prefix)
xml_part <- function(file) {
  doc <- read_xml(file)
  ns <- xml_ns(doc); uri <- unname(ns[names(ns) == "d1"])
  nsv <- if (length(uri)) c(x = uri[1]) else c(x = "urn:none")
  fix <- function(xp) if (length(uri)) xp else gsub("x:", "", xp, fixed = TRUE)
  list(doc = doc, ns = c(nsv, ns[names(ns) != "d1"]), fix = fix,
       all = function(node, xp) xml_find_all(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       chr = function(node, xp) xml_find_chr(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       num = function(node, xp) xml_find_num(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       first = function(node, xp) xml_find_first(node, fix(xp), c(nsv, ns[names(ns) != "d1"])))
}

col_number <- function(letters) {
  vapply(strsplit(letters, ""), function(ch) { n <- 0; for (c in ch) n <- n * 26 + (utf8ToInt(c) - 64); n }, 0)
}

# open a workbook: sheet names and where each sheet's XML lives (unzipped to a temp folder)
xl_open <- function(path) {
  dir <- tempfile("xl"); dir.create(dir)
  utils::unzip(path, exdir = dir)
  f <- function(...) file.path(dir, ...)
  W <- xml_part(f("xl", "workbook.xml"))
  sh <- W$all(W$doc, "//x:sheets/x:sheet")
  # sheet links in the transitional namespace only: openpyxl finds no sheets in 'strict' OOXML files
  rid <- if (length(sh)) xml_attr(sh, "r:id", ns = c(r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships")) else character(0)
  R <- xml_part(f("xl", "_rels", "workbook.xml.rels"))
  rl <- xml_find_all(R$doc, "//*[local-name()='Relationship']")
  target <- xml_attr(rl, "Target")[match(rid, xml_attr(rl, "Id"))]
  target <- ifelse(grepl("^/", target), sub("^/", "", target), file.path("xl", target))
  target <- vapply(target, function(t) { while (grepl("[^/]+/\\.\\./", t)) t <- sub("[^/]+/\\.\\./", "", t); t }, "", USE.NAMES = FALSE)
  ok <- !is.na(rid) & !is.na(target) & file.exists(f(target))
  pr <- W$first(W$doc, "//x:workbookPr")
  d1904 <- !is.na(pr) && tolower(xml_attr(pr, "date1904", default = "false")) %in% c("1", "true")
  # shared strings: plain text plus rich-text runs (not phonetic runs); openpyxl drops 'x005F_'
  ss <- character(0)
  sst <- list.files(f("xl"), "^sharedStrings\\.xml$", ignore.case = TRUE, full.names = TRUE)
  if (length(sst)) {
    S <- xml_part(sst[1])
    si <- S$all(S$doc, "//x:si")
    ss <- if (length(si)) S$chr(si, "string(./x:t)") else character(0)
    rich <- if (length(si)) which(S$num(si, "count(./x:r)") > 0) else integer(0)
    for (i in rich) ss[i] <- paste(xml_text(S$all(si[[i]], "./x:t|./x:r/x:t")), collapse = "")
    ss <- gsub("x005F_", "", ss, fixed = TRUE)
  }
  # styles whose number format is a date
  dates <- integer(0)
  if (file.exists(f("xl", "styles.xml"))) {
    St <- xml_part(f("xl", "styles.xml"))
    nf <- St$all(St$doc, "//x:numFmts/x:numFmt")
    custom <- setNames(xml_attr(nf, "formatCode"), xml_attr(nf, "numFmtId"))
    xf <- St$all(St$doc, "//x:cellXfs/x:xf")
    id <- xml_attr(xf, "numFmtId", default = "0")
    fmt <- ifelse(id %in% names(custom), custom[id], BUILTIN_CODES[id])
    dates <- which(!is.na(fmt) & vapply(fmt, function(x) !is.na(x) && is_date_format(x), TRUE)) - 1L
  }
  list(path = path, dir = dir, sheets = xml_attr(sh, "name")[ok], targets = target[ok],
       strings = ss, date_styles = dates, date1904 = d1904)
}

excel_datetime <- function(v, date1904) {
  day <- floor(v); frac <- v - day
  ms <- pyround(frac * 86400 * 1000)
  is_time <- v >= 0 & v < 1 & ms < 86400000
  if (!date1904) day <- day + ifelse(v > 0 & v < 60, 1, 0)
  base <- if (date1904) as.POSIXct("1904-01-01", tz = "UTC") else as.POSIXct("1899-12-30", tz = "UTC")
  t <- base + day * 86400 + ms / 1000
  out <- format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  us <- (ms %% 1000) * 1000
  out <- ifelse(us > 0, sprintf("%s.%06d", out, as.integer(us)), out)
  out[is_time] <- sub("^\\S+ ", "", out[is_time])
  out
}

xl_sheet <- function(book, sheet) {
  if (is.character(book)) book <- xl_open(book)
  k <- match(sheet, book$sheets)
  if (is.na(k)) stop(sprintf("no sheet %s", sheet))
  P <- xml_part(file.path(book$dir, book$targets[k])); doc <- P$doc
  dim <- xml_attr(P$first(doc, "//x:dimension"), "ref")
  max_row <- max_col <- NA
  if (!is.na(dim)) {
    m <- regmatches(dim, regexec("^\\$?([A-Z]+)\\$?(\\d+)(?::\\$?([A-Z]+)\\$?(\\d+))?$", dim))[[1]]
    if (length(m)) {
      max_col <- col_number(if (nzchar(m[4])) m[4] else m[2]); max_row <- as.numeric(if (nzchar(m[5])) m[5] else m[3])
    }
  }
  rows <- P$all(doc, "//x:sheetData/x:row")
  rr <- xml_attr(rows, "r")
  rn <- suppressWarnings(as.numeric(rr))
  if (anyNA(rn)) { prev <- 0; for (i in seq_along(rn)) { if (is.na(rn[i])) rn[i] <- prev + 1; prev <- rn[i] } }
  keep_row <- rn > c(0, cummax(rn)[-length(rn)])      # openpyxl skips rows that go backwards
  cells <- P$all(doc, "//x:sheetData/x:row/x:c")      # document order, row by row
  ncell <- if (length(rows)) P$num(rows, "count(./x:c)") else numeric(0)
  crow <- rep(rn, ncell); ckeep <- rep(keep_row, ncell)
  ref <- xml_attr(cells, "r")
  cl <- gsub("[$0-9]", "", ref); ul <- unique(cl)
  ccol <- col_number(ul)[match(cl, ul)]
  if (anyNA(ref)) {                                   # cells without a reference follow the previous one
    pos <- unlist(lapply(ncell[ncell > 0], seq_len)); start <- cumsum(c(0, ncell[ncell > 0]))
    for (i in which(is.na(ref))) ccol[i] <- if (pos[i] == 1) 1 else ccol[i - 1] + 1
  }
  t <- xml_attr(cells, "t", default = "n")
  s <- as.integer(xml_attr(cells, "s", default = "0"))
  v <- xml_text(cells)                                 # fast; cells holding more than <v> are redone below
  odd <- P$all(doc, "//x:sheetData/x:row/x:c[x:f or x:is or count(*) > 1]")
  if (length(odd)) {
    k <- match(xml_attr(odd, "r"), ref)
    v[k] <- P$chr(odd, "string(./x:v)")
  }
  v[v == ""] <- NA
  v[t == "inlineStr"] <- NA
  nr <- if (is.na(max_row)) (if (length(crow)) max(crow[ckeep], 0) else 0) else max_row
  nc <- if (is.na(max_col)) (if (length(ccol)) max(ccol[ckeep], 0) else 0) else max_col
  use <- ckeep & crow <= nr & ccol <= nc & (!is.na(v) | t == "inlineStr")
  type <- matrix("", nr, nc); str <- matrix(NA_character_, nr, nc); num <- matrix(NA_real_, nr, nc)
  idx <- cbind(crow, ccol)
  # numbers (and dates)
  k <- which(use & t == "n")
  if (length(k)) {
    isf <- grepl("[.eE]", v[k])
    x <- parse_num_text(v[k])
    dt <- s[k] %in% book$date_styles
    tt <- ifelse(dt, "d", ifelse(isf, "f", "i"))
    sv <- sub("^(-?)0+(?=\\d)", "\\1", sub("^\\+", "", v[k]), perl = TRUE)
    if (any(isf & !dt)) sv[isf & !dt] <- pyfloat(x[isf & !dt])
    if (any(dt)) sv[dt] <- excel_datetime(x[dt], book$date1904)
    type[idx[k, , drop = FALSE]] <- tt; str[idx[k, , drop = FALSE]] <- sv
    num[idx[k, , drop = FALSE]] <- ifelse(dt, NA, x)
  }
  k <- which(use & t == "s")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "s"; str[idx[k, , drop = FALSE]] <- book$strings[as.integer(v[k]) + 1] }
  k <- which(use & t %in% c("str", "e"))
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "s"; str[idx[k, , drop = FALSE]] <- v[k] }
  k <- which(use & t == "b")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "b"; str[idx[k, , drop = FALSE]] <- ifelse(as.integer(v[k]) != 0, "True", "False") }
  k <- which(use & t == "inlineStr")
  if (length(k)) {
    txt <- vapply(k, function(i) { is <- P$first(cells[[i]], "./x:is")
      if (inherits(is, "xml_missing")) NA_character_ else paste(xml_text(P$all(is, "./x:t|./x:r/x:t")), collapse = "") }, "")
    ok <- !is.na(txt)
    type[idx[k[ok], , drop = FALSE]] <- "s"; str[idx[k[ok], , drop = FALSE]] <- txt[ok]
  }
  k <- which(use & t == "d")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "d"; str[idx[k, , drop = FALSE]] <- sub("T", " ", sub("Z$", "", v[k])) }
  list(type = type, str = str, num = num, name = sheet)
}

xl_close <- function(book) unlink(book$dir, recursive = TRUE)

# ---------------------------------------------------------------- Python value semantics for cells

PY_SPACE <- "[\\s\u001c-\u001f\u0085   -     　]"   # str.isspace()
py_strip <- function(s) gsub(sprintf("^%s+|%s+$", PY_SPACE, PY_SPACE), "", s, perl = TRUE)
py_rstrip_chars <- function(s, chars) sub(sprintf("[%s]+$", chars), "", s, perl = TRUE)
PYFLOAT_RX <- "^[+-]?(((\\d(_?\\d)*)?\\.\\d(_?\\d)*|\\d(_?\\d)*\\.?)([eE][+-]?\\d(_?\\d)*)?|inf|infinity|nan)$"

# float(s) for a stripped string, NA when Python would raise
py_float_str <- function(s) {
  out <- rep(NA_real_, length(s))
  ok <- !is.na(s) & grepl(PYFLOAT_RX, s, perl = TRUE, ignore.case = TRUE)
  if (any(ok)) {
    t <- gsub("_", "", s[ok]); l <- tolower(sub("^[+-]", "", t)); neg <- startsWith(t, "-")
    v <- rep(NA_real_, length(t))
    sp <- l %in% c("inf", "infinity", "nan")
    v[sp] <- ifelse(l[sp] == "nan", NaN, ifelse(neg[sp], -Inf, Inf))
    j <- which(!sp)
    if (length(j)) {
      x <- sub("^\\+", "", t[j]); x <- sub("^(-?)\\.", "\\10.", x); x <- sub("\\.([eE]|$)", ".0\\1", x)
      x <- sub("^(-?)0+(?=\\d)", "\\1", x, perl = TRUE)
      v[j] <- parse_num_text(x)
    }
    out[ok] <- v
  }
  out
}

# common.py _num(), vectorised over cells given as (type, str, num)
cell_num <- function(type, str, num) {
  out <- rep(NA_real_, length(type))
  k <- type %in% c("i", "f"); out[k] <- num[k]
  k <- type == "b"; out[k] <- ifelse(str[k] == "True", 1, 0)
  k <- which(type == "s" & str != "")
  if (length(k)) {
    s <- gsub("[,%]", "", py_strip(str[k]))
    v <- py_float_str(s)
    v[s %in% c("-", "*")] <- 0
    out[k] <- v
  }
  out
}
# str(value) of cells: 'None' when empty
cell_str <- function(type, str) ifelse(type == "", "None", str)
# value not in (None, "")
cell_filled <- function(type, str) type != "" & !(type == "s" & str == "")
# a cell as an R value for JSON: NULL, string, integer, double or logical
cell_value <- function(S, i, j) {
  if (i > nrow(S$type) || j > ncol(S$type)) return(NULL)
  t <- S$type[i, j]
  switch(t, "s" = S$str[i, j], "d" = S$str[i, j], "b" = S$str[i, j] == "True",
         "i" = if (abs(S$num[i, j]) < .Machine$integer.max) as.integer(S$num[i, j]) else S$num[i, j],
         "f" = S$num[i, j], NULL)
}

# one row of a sheet as vectors, padded with empty cells to width n
sheet_row <- function(S, i, n = ncol(S$type)) {
  w <- ncol(S$type); k <- seq_len(min(n, w))
  pad <- max(0, n - w)
  list(type = c(S$type[i, k], rep("", pad)), str = c(S$str[i, k], rep(NA, pad)), num = c(S$num[i, k], rep(NA, pad)))
}
sub_sheet <- function(S, rows = seq_len(nrow(S$type)), cols = seq_len(ncol(S$type))) {
  list(type = S$type[rows, cols, drop = FALSE], str = S$str[rows, cols, drop = FALSE],
       num = S$num[rows, cols, drop = FALSE], name = S$name)
}

pyset <- function(l, name, value) { if (is.null(value)) l[name] <- list(NULL) else l[[name]] <- value; l }
or_null <- function(x) if (length(x) == 0 || (length(x) == 1 && is.na(x))) NULL else x

# ---------------------------------------------------------------- codes for crossbreaks

break_var_std <- function(group) {
  g <- tolower(py_strip(if (is.null(group) || is.na(group)) "" else group))
  if (g %in% c("", "total", "all")) return("total")
  if (g %in% c("gender", "sex")) return("sex")
  if (startsWith(g, "age")) return("age")
  if (grepl("2024", g, fixed = TRUE) || startsWith(g, "ge2024")) return("ge2024")
  if (grepl("2019", g, fixed = TRUE)) return("ge2019")
  if (grepl("eu", g, fixed = TRUE)) return("euref")
  if (grepl("region", g, fixed = TRUE)) return("region")
  if (grepl("country", g, fixed = TRUE) || grepl("nation", g, fixed = TRUE)) return("nation")
  if (grepl("headline", g, fixed = TRUE) || grepl("voting intention", g, fixed = TRUE)) return("current_vi")
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", g))
}

break_std <- function(group, label) {
  v <- break_var_std(group); lab <- py_strip(label); l <- tolower(lab)
  if (v == "total") return("total")
  if (v %in% c("ge2024", "ge2019", "current_vi")) { c <- party_code1(lab); return(paste0(v, ":", if (is.na(c)) l else c)) }
  if (v == "sex") return(paste0("sex:", if (startsWith(l, "m")) "male" else if (startsWith(l, "f") || startsWith(l, "w")) "female" else l))
  paste0(v, ":", l)
}

# ---------------------------------------------------------------- grid sheets

N_ROW_NAMES <- c("unweighted n", "filtered n", "weighted n", "unweighted base", "weighted base")
STOP_ROWS <- c("weight", "return to index")

# common.py parse_grid: a crosstab sheet with a group row, a label row ('All'/'Total' in column 2-4),
# optional 'Base' rows, option rows (proportions, each optionally followed by an unlabelled count row),
# 'Unweighted N' / 'Weight' rows. Proportions come back as percentages.
parse_grid <- function(S) {
  nr <- nrow(S$type); nc0 <- ncol(S$type)
  hit <- NULL
  for (i in seq_len(nr)) {
    for (c in 2:4) if (c <= nc0 && py_strip(cell_str(S$type[i, c], S$str[i, c])) %in% c("All", "Total")) { hit <- c(i, c); break }
    if (!is.null(hit)) break
  }
  if (is.null(hit)) stop(sprintf("sheet '%s': no 'All'/'Total' header row", S$name))
  li <- hit[1]; c0 <- hit[2]
  if (c0 > 2) {                                    # data starts further right: fold the leading columns into one
    f <- cell_filled(S$type[, 1:(c0 - 1), drop = FALSE], S$str[, 1:(c0 - 1), drop = FALSE])
    first <- apply(f, 1, function(r) if (any(r)) which(r)[1] else NA)
    pick <- function(m, empty) { v <- rep(empty, nr); k <- which(!is.na(first)); v[k] <- m[cbind(k, first[k])]; v }
    S <- list(type = cbind(pick(S$type[, 1:(c0 - 1), drop = FALSE], ""), S$type[, c0:nc0, drop = FALSE]),
              str = cbind(pick(S$str[, 1:(c0 - 1), drop = FALSE], NA), S$str[, c0:nc0, drop = FALSE]),
              num = cbind(pick(S$num[, 1:(c0 - 1), drop = FALSE], NA), S$num[, c0:nc0, drop = FALSE]), name = S$name)
  }
  W <- ncol(S$type)
  lf <- cell_filled(S$type[li, ], S$str[li, ])
  ncol_ <- max(which(lf))                          # 1-based count, = Python ncol
  groups <- character(0); cur <- "Total"
  for (c in 2:ncol_) {
    g_t <- if (li > 1 && c <= W) S$type[li - 1, c] else ""
    g_s <- if (li > 1 && c <= W) S$str[li - 1, c] else NA
    if (cell_filled(g_t, g_s)) cur <- py_strip(g_s)
    groups <- c(groups, if (c > 2) cur else "Total")
  }
  cols <- lapply(2:ncol_, function(c) list(break_var = groups[c - 1], break_label = py_strip(cell_str(S$type[li, c], S$str[li, c]))))
  hrows <- if (li - 2 >= 1) seq_len(li - 2) else if (li == 1) seq_len(nr - 1) else integer(0)
  header_text <- character(0)
  for (i in hrows) for (c in seq_len(W)) if (S$type[i, c] == "s" && nzchar(py_strip(S$str[i, c]))) header_text <- c(header_text, py_strip(S$str[i, c]))
  out <- list(header_text = header_text, columns = cols, bases = list(), options = list(),
              n_unweighted = NULL, n_weighted = NULL, weight_name = NULL)
  vcols <- 2:ncol_
  rowvals <- function(i) { r <- sheet_row(S, i, ncol_); cell_num(r$type[vcols], r$str[vcols], r$num[vcols]) }
  i <- li + 1
  while (i <= nr) {
    t0 <- S$type[i, 1]; s0 <- S$str[i, 1]
    key <- if (t0 == "") "" else tolower(py_strip(s0))
    if (key %in% STOP_ROWS) {
      if (key == "weight") out <- pyset(out, "weight_name", cell_value(S, i, 2))
      break
    }
    if (startsWith(key, "base")) {
      vals <- rowvals(i)
      out$bases[[length(out$bases) + 1]] <- list(text = py_strip(s0), values = vals)
      if (grepl("unweighted", key, fixed = TRUE)) out$n_unweighted <- vals
      else if (grepl("weighted", key, fixed = TRUE)) out$n_weighted <- vals
    } else if (key %in% N_ROW_NAMES) {
      vals <- rowvals(i)
      if (grepl("unweighted", key, fixed = TRUE)) out$n_unweighted <- vals else out$n_weighted <- vals
    } else if (cell_filled(t0, s0) && any(!is.na(vals <- rowvals(i)))) {
      opt <- list(label = py_strip(s0), pct = ifelse(is.na(vals), NA, pyround(vals * 100, 4)), count = NULL)
      if (i + 1 <= nr && !cell_filled(S$type[i + 1, 1], S$str[i + 1, 1])) {
        nv <- rowvals(i + 1)
        if (any(!is.na(nv))) { opt$count <- nv; i <- i + 1 }
      }
      out$options[[length(out$options) + 1]] <- opt
    }
    i <- i + 1
  }
  out
}

# options + long results records from a parsed grid
grid_to_records <- function(poll_id, question_ref, table_base, grid) {
  options <- list(); results <- list()
  for (pos in seq_along(grid$options)) {
    o <- grid$options[[pos]]
    code <- party_code1(o$label)
    options[[pos]] <- list(poll_id = poll_id, question_ref = question_ref, position = pos, label = o$label,
                           party_code = or_null(code))
    for (ci in seq_along(grid$columns)) {
      p <- if (ci <= length(o$pct)) o$pct[ci] else NA
      if (is.na(p)) next
      col <- grid$columns[[ci]]
      results[[length(results) + 1]] <- list(
        poll_id = poll_id, question_ref = question_ref, table_base = table_base,
        break_var = col$break_var, break_label = col$break_label, break_std = break_std(col$break_var, col$break_label),
        option_label = o$label, party_code = or_null(code), pct = p,
        n_weighted = if (length(o$count)) or_null(o$count[ci]) else NULL,
        n_unweighted_col = if (length(grid$n_unweighted)) or_null(grid$n_unweighted[ci]) else NULL,
        n_weighted_col = if (length(grid$n_weighted)) or_null(grid$n_weighted[ci]) else NULL)
    }
  }
  list(options = options, results = results)
}

# Total-column shares of the headline table by party code (OTH summed). A party whose figures are
# all blank or zero stays the integer 0, as in Python.
headline_from_grid <- function(grid, label_map = NULL) {
  out <- list()
  for (o in grid$options) {
    code <- if (!is.null(label_map) && !is.null(label_map[[o$label]])) label_map[[o$label]] else party_code1(o$label)
    if (is.na(code) || code %in% c("DK", "WNV", "REFUSED")) next
    p <- o$pct[1]
    add <- if (is.na(p) || p == 0) 0L else p
    prev <- if (is.null(out[[code]])) 0L else out[[code]]
    out[[code]] <- if (is.integer(prev) && is.integer(add)) 0L else pyround(prev + add, 4)
  }
  out
}

# key/value pairs from a cover sheet (first filled cell -> next filled cell, as a cell value), plus
# every string kept verbatim
cover_lookup <- function(S) {
  kv <- list(); texts <- character(0)
  for (i in seq_len(nrow(S$type))) {
    f <- which(cell_filled(S$type[i, ], S$str[i, ]))
    if (!length(f)) next
    for (j in f) if (S$type[i, j] == "s" && nzchar(py_strip(S$str[i, j]))) texts <- c(texts, py_strip(S$str[i, j]))
    if (length(f) >= 2 && S$type[i, f[1]] == "s") {
      k <- tolower(py_strip(py_rstrip_chars(py_strip(S$str[i, f[1]]), ":")))
      kv <- pyset(kv, k, cell_value(S, i, f[2]))
    }
  }
  list(kv = kv, texts = texts)
}
kv_first <- function(kv, prefix) { if (!length(kv)) return(NULL); k <- which(startsWith(names(kv), prefix)); if (length(k)) kv[[k[1]]] else NULL }
py_str_value <- function(v) if (is.null(v)) "None" else if (is.logical(v)) (if (v) "True" else "False") else if (is.double(v)) pyfloat(v) else as.character(v)

find_text <- function(texts, pattern) { k <- grep(pattern, texts, ignore.case = TRUE, perl = TRUE); if (length(k)) texts[k[1]] else NULL }

new_poll <- function(pollster_id, ...) {
  base <- list(poll_id = NULL, pollster_id = pollster_id, client = NULL, commissioner_type = "self",
               poll_type = "standard_vi", fieldwork_start = NULL, fieldwork_end = NULL,
               published_date = NULL, geography_sampled = "GB", geography_vi_base = "GB",
               mode = "online_panel", panel_provider = NULL, sample_size_total = NULL,
               sample_size_vi_unweighted = NULL, sample_size_vi_weighted = NULL, pooled_waves = FALSE,
               weighting_text = NULL, turnout_text = NULL, dk_text = NULL, headline_table_ref = NULL,
               headline_definition_text = NULL, headline_method = "direct", methodology_text = NULL,
               bpc_statement = NULL, source_page_url = NULL, tables_url = NULL, raw_file = NULL,
               raw_sha256 = NULL, scraped_at = now_iso(), scraper = NULL, extraction_status = "auto",
               notes = NULL, series = pollster_id, fieldwork_text = NULL, weighted = TRUE)
  kw <- list(...)
  for (k in names(kw)) base <- pyset(base, k, kw[[k]])
  base
}

# ---------------------------------------------------------------- date checks and manual overrides

# Catch year errors in fieldwork dates against the publication date, and fix them with a note:
# fieldwork after publication -> back a year; >150 days before -> forward (unless fix_old = FALSE)
sanity_dates <- function(poll, fix_old = TRUE) {
  pub <- poll$published_date
  if (is.null(pub) || !nzchar(pub) || is.null(poll$fieldwork_end)) return(poll)
  pub <- as.Date(substr(pub, 1, 10))
  fs <- as.Date(poll$fieldwork_start); fe <- as.Date(poll$fieldwork_end)
  shift <- function(years) {
    a <- as.POSIXlt(fs); b <- as.POSIXlt(fe); a$year <- a$year + years; b$year <- b$year + years
    a <- as.Date(a); b <- as.Date(b)
    bad <- function(d0, d1) format(d0, "%m-%d") != format(d1, "%m-%d")
    if (bad(fs, a) || bad(fe, b)) return(list(fs + 365 * years, fe + 365 * years))   # 29 Feb
    list(a, b)
  }
  new <- NULL
  if (fe > pub + 1) new <- shift(-1)
  else if (fix_old && fe < pub - 150) {
    k <- as.integer(format(pub, "%Y")) - as.integer(format(fe, "%Y"))
    cand <- shift(k)
    new <- if (cand[[2]] <= pub + 1) cand else shift(k - 1)
  }
  if (!is.null(new)) {
    note <- sprintf("Fieldwork dates corrected from %s..%s to %s..%s (inconsistent with publication/upload date %s).",
                    iso(fs), iso(fe), iso(new[[1]]), iso(new[[2]]), iso(pub))
    poll$notes <- py_strip(paste(if (is.null(poll$notes)) "" else poll$notes, note))
    poll$fieldwork_start <- iso(new[[1]]); poll$fieldwork_end <- iso(new[[2]])
    suffix <- sub("^.*?-\\d{4}-\\d{2}-\\d{2}", "", poll$poll_id, perl = TRUE)
    poll$poll_id <- paste0(poll$pollster_id, "-", iso(new[[2]]), suffix)
    poll$date_corrected <- TRUE
  }
  poll
}

OVERRIDES <- file.path(REPO, "registry", "overrides.csv")

# hand corrections from registry/overrides.csv, matched on tables_url; each is noted
apply_overrides <- function(poll) {
  if (!file.exists(OVERRIDES)) return(poll)
  ov <- read_chr(OVERRIDES)
  for (i in which(ov$tables_url == poll$tables_url)) {
    f <- ov$field[i]; val <- ov$value[i]
    old <- py_str_value(poll[[f]])
    poll[[f]] <- val
    poll$notes <- py_strip(paste0(if (is.null(poll$notes)) "" else poll$notes,
                                  sprintf(" Override %s: %s -> %s (%s).", f, old, val, ov$reason[i])))
    if (f == "fieldwork_end") {
      suffix <- sub("^.*?-\\d{4}-\\d{2}-\\d{2}", "", poll$poll_id, perl = TRUE)
      poll$poll_id <- paste0(poll$pollster_id, "-", val, suffix)
    }
    poll$overridden <- TRUE
  }
  poll
}

# ---------------------------------------------------------------- stacked tables (one sheet, many tables)

N_NAMES_RX <- "(?i)^(unweighted|weighted)( total| n| row| base)?(\\n)?$|^base: total(\\n)?$"
STOP_RX <- "(?i)^(weight:|filter:|back to toc|return to index)"
REGIONS <- c("london", "north east", "north west", "yorkshire and the humber", "east midlands",
             "west midlands", "east of england", "east england", "south east", "south west", "scotland",
             "wales", "northern ireland", "north", "midlands", "south")

guess_group <- function(label) {
  l <- tolower(label)
  if (l == "total") return("Total")
  if (l %in% c("male", "female", "men", "women")) return("Gender")
  if (grepl("\\d+\\s*(-|to)\\s*\\d+|\\d+\\+|aged", l, perl = TRUE) && !grepl("£", l, fixed = TRUE)) return("Age")
  if (grepl("£", l, fixed = TRUE) || grepl("income", l, fixed = TRUE)) return("Income")
  if (l %in% REGIONS) return("Region")
  if (party_code1(label) %in% c("CON", "LAB", "LD", "REF", "GRN", "SNP", "PC", "OTH", "RB", "YP")) return("Party (unlabelled)")
  "Crossbreak"
}

# Split a sheet holding many crosstabs into tables (Survation, BMG/WinCross, Freshwater layouts).
# is_title(S, i) says whether row i starts a table. Returns a list of tables:
# list(title, texts, label_col, columns, n_unweighted, n_weighted, options = list(list(label, pct, count)))
parse_stacked <- function(S, is_title, headerless_total_col = NULL) {
  nr <- nrow(S$type); W <- ncol(S$type)
  starts <- which(vapply(seq_len(nr), function(i) isTRUE(is_title(S, i)), TRUE))
  is_s <- S$type == "s"
  strip_s <- matrix("", nr, W); strip_s[is_s] <- py_strip(S$str[is_s])
  isnum <- S$type %in% c("i", "f", "b")
  dim(isnum) <- dim(S$type)
  is_numish <- isnum | (is_s & strip_s %in% c("-", "*"))
  dim(is_numish) <- dim(S$type)
  tables <- list()
  for (k in seq_along(starts)) {
    s <- starts[k]; e <- if (k < length(starts)) starts[k + 1] - 1 else nr
    B <- sub_sheet(S, s:e); bs <- matrix(strip_s[s:e, , drop = FALSE], ncol = W); bnum <- matrix(is_numish[s:e, , drop = FALSE], ncol = W)
    bis_s <- matrix(is_s[s:e, , drop = FALSE], ncol = W)
    f0 <- which(cell_filled(B$type[1, ], B$str[1, ]))
    title <- py_strip(cell_str(B$type[1, f0[1]], B$str[1, f0[1]]))
    ti <- which(apply(bis_s & bs == "Total", 1, any))[1]
    if (is.na(ti) && !is.null(headerless_total_col)) {
      # no column-header row at all (Freshwater, Jan 2026): first value column is Total, the rest unlabelled
      htc <- headerless_total_col + 1
      synth_t <- rep("", W); synth_s <- rep(NA_character_, W)
      synth_t[htc] <- "s"; synth_s[htc] <- "Total"
      if (htc < W) for (j in (htc + 1):W) if (nrow(B$type) > 1 && any(bnum[-1, j])) { synth_t[j] <- "s"; synth_s[j] <- sprintf("Unlabelled column %d", j - 1) }
      ins <- function(m, row) rbind(m[1, , drop = FALSE], row, m[-1, , drop = FALSE])
      B <- list(type = ins(B$type, synth_t), str = ins(B$str, synth_s), num = ins(B$num, rep(NA_real_, W)), name = B$name)
      bis_s <- B$type == "s"; bs <- matrix("", nrow(B$type), W); bs[bis_s] <- py_strip(B$str[bis_s])
      bnum <- (B$type %in% c("i", "f", "b")) | (bis_s & bs %in% c("-", "*")); dim(bnum) <- dim(B$type)
      ti <- 2
    }
    if (is.na(ti)) next
    nb <- nrow(B$type)
    tc <- which(bis_s[ti, ] & bs[ti, ] == "Total")[1]
    later <- function(i) if (i < 1 || i > nb) integer(0) else { j <- which(bis_s[i, ] & nzchar(bs[i, ])); j[j > tc] }
    if (length(later(ti + 1)) > length(later(ti))) {          # Survation: the Total row is the group row
      grow <- ti; li <- ti + 1
      lj <- later(ti + 1)
      labels <- setNames(c("Total", bs[ti + 1, lj]), c(tc, lj))
    } else {
      grow <- if (ti > 1 && length(later(ti - 1))) ti - 1 else NA
      li <- ti
      lj <- c(tc, later(ti))
      labels <- setNames(bs[ti, lj], lj)
    }
    cols <- sort(as.integer(names(labels)))
    labels <- labels[as.character(cols)]
    groups <- character(0); cur <- "Total"
    for (j in tc:max(cols)) {
      if (!is.na(grow) && bis_s[grow, j] && nzchar(bs[grow, j])) cur <- bs[grow, j]
      groups[as.character(j)] <- if (j == tc) "Total" else cur
    }
    body <- if (li + 1 <= nb) (li + 1):nb else integer(0)
    lc <- 1
    if (tc > 1 && length(body)) {
      has <- which(apply(bis_s[body, seq_len(tc - 1), drop = FALSE] & nzchar(bs[body, seq_len(tc - 1), drop = FALSE]), 2, any))
      if (length(has)) lc <- max(has)
    }
    texts <- character(0)
    for (i in seq_len(li)) for (j in seq_len(W)) if (bis_s[i, j] && nzchar(bs[i, j])) texts <- c(texts, bs[i, j])
    t <- list(title = title, texts = texts, label_col = lc - 1L,
              columns = lapply(cols, function(j) list(break_var = if (!is.na(grow)) groups[[as.character(j)]] else guess_group(labels[[as.character(j)]]),
                                                      break_label = labels[[as.character(j)]])),
              n_unweighted = NULL, n_weighted = NULL, options = list())
    last <- ""
    for (i in body) {
      lt <- B$type[i, lc]; ls <- B$str[i, lc]
      lab <- NULL
      if (lt %in% c("i", "f", "b")) {
        x <- if (lt == "b") (if (ls == "True") 1 else 0) else B$num[i, lc]
        lab <- if (x == round(x)) sprintf("%.0f", x) else pyfloat(x)
      } else if (lt == "s") lab <- py_strip(ls)
      else if (lt == "d") lab <- ls
      truthy_lab <- !is.null(lab) && nzchar(lab)
      if (lt %in% c("s", "i", "f", "b") && !is.null(lab) && grepl(STOP_RX, lab, perl = TRUE)) {
        t$texts <- c(t$texts, lab)
        if (startsWith(tolower(lab), "back") || startsWith(tolower(lab), "return")) break
        next
      }
      vt <- B$type[i, cols]; vs <- B$str[i, cols]; vn <- B$num[i, cols]
      if (truthy_lab && grepl(N_NAMES_RX, lab, perl = TRUE)) {
        nums <- cell_num(vt, vs, vn)
        if (startsWith(tolower(lab), "unweighted")) t$n_unweighted <- nums else t$n_weighted <- nums
        last <- "n"; next
      }
      if (truthy_lab && startsWith(tolower(lab), "base")) { t$texts <- c(t$texts, lab); next }
      if (truthy_lab && any(bnum[i, cols])) {
        nums <- cell_num(vt, vs, vn)
        o <- list(label = lab, pct = NULL, count = NULL)
        if (all(is.na(nums) | nums <= 1)) o$pct <- ifelse(is.na(nums), NA, pyround(nums * 100, 4)) else o$count <- nums
        t$options[[length(t$options) + 1]] <- o
        last <- "opt"; next
      }
      if (!truthy_lab && last == "opt" && any(vt %in% c("i", "f", "b"))) {
        nums <- cell_num(vt, vs, vn)
        o <- t$options[[length(t$options)]]
        if (is.null(o$pct) && all(is.na(nums) | nums <= 1)) { o$pct <- ifelse(is.na(nums), NA, pyround(nums * 100, 4)); t$options[[length(t$options)]] <- o }
        last <- "pct"
      }
    }
    for (m in seq_along(t$options)) {                # counts only (no proportion row): from the weighted base
      o <- t$options[[m]]
      if (is.null(o$pct) && length(o$count) && length(t$n_weighted)) {
        n <- min(length(o$count), length(t$n_weighted)); c_ <- o$count[seq_len(n)]; w <- t$n_weighted[seq_len(n)]
        o$pct <- ifelse(!is.na(c_) & !is.na(w) & w != 0, pyround(c_ / w * 100, 4), NA)
        t$options[[m]] <- o
      }
    }
    tables[[length(tables) + 1]] <- t
  }
  tables
}

stacked_to_records <- function(poll_id, question_ref, stage, t) {
  g <- list(columns = t$columns, n_unweighted = t$n_unweighted, n_weighted = t$n_weighted,
            options = lapply(t$options, function(o) list(label = o$label, pct = if (is.null(o$pct)) numeric(0) else o$pct, count = o$count)))
  grid_to_records(poll_id, question_ref, stage, g)
}

# every filled cell in reading order, as R values (for cover sheets laid out side by side)
sheet_cells <- function(S) {
  out <- list()
  for (i in seq_len(nrow(S$type))) for (j in which(cell_filled(S$type[i, ], S$str[i, ]))) out[[length(out) + 1]] <- cell_value(S, i, j)
  out
}

# ---------------------------------------------------------------- per-poll JSON and crosstab files

write_extracted <- function(d) {
  dir <- file.path(EXTRACTED, d$poll$pollster_id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, paste0(d$poll$poll_id, ".json"))
  write_json_py(d, f, indent = 1)
  f
}

CROSSTABS <- outp("crosstabs")
CROSSTAB_COLS <- c("poll_id", "question_ref", "table_base", "break_var", "break_label", "break_std", "option_label",
                   "party_code", "pct", "n_weighted", "n_unweighted_col", "n_weighted_col")
crosstab_file <- function(poll_id) {
  m <- regmatches(poll_id, regexec("^(.+?)-(\\d{4})-\\d{2}-\\d{2}", poll_id))[[1]]
  file.path(CROSSTABS, sprintf("%s_%s.csv", m[2], m[3]))
}

# ---------------------------------------------------------------- small Python-isms for scrapers

py_truthy <- function(v) !(is.null(v) || (length(v) == 1 && (is.na(v) || (is.character(v) && !nzchar(v)) ||
                                                            (is.numeric(v) && v == 0) || (is.logical(v) && !v))))
kv_get <- function(kv, key) if (!length(kv) || !(key %in% names(kv))) NULL else kv[[key]]
# common.py _num() of a single cell value (NULL, string, number, logical) -> number or NA
value_num <- function(v) {
  if (is.null(v)) return(NA_real_)
  if (is.logical(v)) return(if (v) 1 else 0)
  if (is.numeric(v)) return(as.numeric(v))
  cell_num("s", as.character(v), NA_real_)
}
# int(_num(v) or 0) or None
int_or_null <- function(v) { x <- value_num(v); if (is.na(x) || x == 0) return(NULL); x <- trunc(x); if (x == 0) NULL else as.integer(x) }
html_unescape <- function(s) {
  if (!grepl("&", s, fixed = TRUE)) return(s)
  xml_text(read_html(charToRaw(enc2utf8(paste0("<html><body><p>", gsub("<", "&lt;", s, fixed = TRUE), "</p></body></html>"))), encoding = "UTF-8"))
}
regex_all <- function(rx, text) {       # all matches of capture group 1 (or the whole match)
  m <- regmatches(text, gregexpr(rx, text, perl = TRUE))[[1]]
  if (!length(m)) return(character(0))
  g <- regmatches(m, regexec(rx, m, perl = TRUE))
  vapply(g, function(x) if (length(x) > 1) x[2] else x[1], "")
}
basename_url <- function(u) tail(strsplit(u, "/", fixed = TRUE)[[1]], 1)

# ---------------------------------------------------------------- records -> CSV, as Python's csv.DictWriter

# str() of each JSON value, vectorised by type: NULL -> "", TRUE -> "True", 2108 (double) -> "2108.0"
py_values <- function(v) {
  out <- character(length(v))
  ty <- vapply(v, function(x) if (is.null(x) || (length(x) == 1 && is.na(x) && !is.nan(x))) "null" else typeof(x), "")
  k <- ty == "double"; if (any(k)) out[k] <- pyfloat(unlist(v[k]))
  k <- ty == "integer"; if (any(k)) out[k] <- as.character(unlist(v[k]))
  k <- ty == "logical"; if (any(k)) out[k] <- ifelse(unlist(v[k]), "True", "False")
  k <- ty == "character"; if (any(k)) out[k] <- unlist(v[k])
  out
}
# list of named records -> data frame of strings; columns in order of first appearance unless given
records_df <- function(records, cols = NULL) {
  if (is.null(cols)) cols <- unique(unlist(lapply(records, names), use.names = FALSE))
  df <- lapply(setNames(cols, cols), function(k) py_values(lapply(records, function(r) r[[k]])))
  as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
}
write_records <- function(records, path, cols = NULL) {
  df <- if (length(records)) records_df(records, cols) else setNames(data.frame(matrix(character(0), 0, length(cols))), cols)
  write_pycsv(df, path)
  invisible(df)
}

# crosstab rows into the per-pollster-year files; with replace_ids, rows for those polls are replaced
# and every other row in the touched files is kept
write_crosstabs <- function(rows, replace_ids = NULL) {
  dir.create(CROSSTABS, recursive = TRUE, showWarnings = FALSE)
  files <- vapply(rows, function(r) crosstab_file(r$poll_id), "")
  touched <- unique(c(files, if (!is.null(replace_ids)) vapply(replace_ids, crosstab_file, "") else character(0)))
  for (path in touched) {
    add <- if (any(files == path)) records_df(rows[files == path], CROSSTAB_COLS) else NULL
    keep <- NULL
    if (!is.null(replace_ids) && file.exists(path)) {
      keep <- read_chr(path)
      keep <- keep[!(keep$poll_id %in% replace_ids), CROSSTAB_COLS, drop = FALSE]
    }
    df <- rbind(if (is.null(keep)) NULL else keep, add)
    if (is.null(df)) df <- setNames(data.frame(matrix(character(0), 0, length(CROSSTAB_COLS))), CROSSTAB_COLS)
    write_pycsv(df, path)
  }
  length(touched)
}

# ---------------------------------------------------------------- PDFs

# Text of each page from pdftools (layout mode), runs of spaces collapsed and blank lines dropped,
# so a table row reads "Label 12 34 56" as pypdf gave it. Empty cells drop out, as they did there.
pdf_pages <- function(path) {
  vapply(pdftools::pdf_text(path), function(p) {
    l <- py_strip(gsub("[ \t ]+", " ", strsplit(p, "\n", fixed = TRUE)[[1]], perl = TRUE))
    paste(l[nzchar(l)], collapse = "\n")
  }, "", USE.NAMES = FALSE)
}

# Python repr() of a string and of a list of strings (used in notes text)
py_repr <- function(s) {
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\n", "\\n", gsub("\r", "\\r", gsub("\t", "\\t", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  if (grepl("'", s, fixed = TRUE) && !grepl("\"", s, fixed = TRUE)) return(paste0("\"", s, "\""))
  paste0("'", gsub("'", "\\'", s, fixed = TRUE), "'")
}
py_repr_list <- function(x) paste0("[", paste(vapply(x, py_repr, ""), collapse = ", "), "]")

# first match of a regex: list(match, groups...) or NULL (perl syntax)
re_search <- function(rx, text) {
  m <- regexec(rx, text, perl = TRUE)[[1]]
  if (m[1] == -1) return(NULL)
  regmatches(text, list(m))[[1]]
}

# Words of each page (pdftools::pdf_data) grouped into lines by position. A row whose label is
# wrapped onto lines above and below its numbers (so the numbers sit on a line of their own) gets
# its label back: text-only lines just above/below and wholly left of the numbers are joined to it.
# Returns per page list(words = data frame with a 'line' column, lines = data frame(id, y, text)).
NUMWORD <- "^\\d[\\d,]*(\\.\\d+)?%?$"
pdf_layout <- function(path, tol = 0.5, wrap_gap = 0.9) {   # both in units of the font height
  lapply(pdftools::pdf_data(path), function(w) {
    w <- as.data.frame(w, stringsAsFactors = FALSE)
    if (!nrow(w)) return(list(words = cbind(w, line = integer(0)), lines = data.frame(id = integer(0), y = numeric(0), text = character(0))))
    w <- w[order(w$y, w$x), ]
    line <- integer(nrow(w)); cur <- 0L; y0 <- -Inf
    for (i in seq_len(nrow(w))) { if (w$y[i] - y0 > tol * max(w$height[i], 1)) { cur <- cur + 1L; y0 <- w$y[i] }; line[i] <- cur }
    w$line <- line
    w <- w[order(w$line, w$x), ]
    w$num <- grepl(NUMWORD, w$text, perl = TRUE)
    ids <- unique(w$line)
    ly <- vapply(ids, function(k) min(w$y[w$line == k]), 0)
    isnum <- vapply(ids, function(k) all(w$num[w$line == k]), TRUE)
    anynum <- vapply(ids, function(k) any(w$num[w$line == k]), TRUE)
    xmin <- vapply(ids, function(k) min(w$x[w$line == k]), 0)
    xmax <- vapply(ids, function(k) max(w$x[w$line == k] + w$width[w$line == k]), 0)
    lh <- vapply(ids, function(k) max(w$height[w$line == k]), 0)
    owner <- ids
    for (k in seq_along(ids)) {
      if (!isnum[k]) next
      for (j in c(k - 1, k + 1)) {
        if (j < 1 || j > length(ids) || owner[j] != ids[j] || anynum[j] || isnum[j]) next
        if (xmax[j] < xmin[k] && abs(ly[k] - ly[j]) <= wrap_gap * lh[k]) owner[j] <- ids[k]
      }
    }
    w$from <- w$line
    w$line <- owner[match(w$line, ids)]
    # merged lines: label words (from above, then below) before the line's own words
    moved <- w$from != w$line
    w <- w[order(w$line, !moved, ifelse(moved, w$from, 0), w$x), ]
    keep <- ids[owner == ids]
    lines <- data.frame(id = keep, y = ly[match(keep, ids)],
                        text = vapply(keep, function(k) paste(w$text[w$line == k], collapse = " "), ""),
                        stringsAsFactors = FALSE)
    list(words = w, lines = lines)
  })
}
