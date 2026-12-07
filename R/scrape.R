# Shared plumbing for the poll scrapers: polite HTTP, the raw-file archive, date parsing, party and crossbreak
# codes, an xlsx reader, table parsers and the PDF layout reader. Sourced after R/common.R.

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
  host <- str_split_i(url, "/", 3)
  last <- .last_hit[[host]]
  if (!is.null(last)) { wait <- DELAY - as.numeric(Sys.time() - last, units = "secs"); if (wait > 0) Sys.sleep(wait) }
  resp <- request(url) %>% req_user_agent(UA) %>% req_timeout(90) %>%
    req_retry(max_tries = 3, backoff = function(i) 3 * i,
              is_transient = function(r) resp_status(r) >= 500) %>%
    req_perform()
  .last_hit[[host]] <- Sys.time()
  resp
}

now_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S+00:00", tz = "UTC")

# ---------------------------------------------------------------- raw archive

MANIFEST_COLS <- c("pollster_id", "url", "source_page_url", "path", "sha256", "bytes", "fetched_at", "published_at")

# a file listed again: its latest row wins, in the order files were first listed
latest_per_url <- function(df) {
  df %>%
    mutate(first_listed = match(url, unique(url))) %>%
    filter(!duplicated(url, fromLast = TRUE)) %>%
    arrange(first_listed) %>%
    select(-first_listed)
}

load_manifest <- function() if (file.exists(MANIFEST)) latest_per_url(read_chr(MANIFEST))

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
    name <- url %>%
      str_remove("/+$") %>%
      str_extract("[^/]*$") %>%
      str_replace_all("[^A-Za-z0-9._-]", "_")
    up <- str_match(url, "/uploads/(\\d{4})/(\\d{2})/")
    if (!is.na(up[1])) name <- sprintf("%s-%s_%s", up[2], up[3], name)   # WordPress reuses basenames across months
  }
  dir.create(file.path(RAW, pollster_id), recursive = TRUE, showWarnings = FALSE)
  rel <- file.path("data", "raw", pollster_id, name)
  if (!is.null(man) && rel %in% man$path && !(url %in% man$url[man$path == rel])) {
    rel <- file.path("data", "raw", pollster_id,
                     str_c(str_sub(digest::digest(url, "sha1", serialize = FALSE), 1, 8), "_", name))
  }
  writeBin(body, file.path(REPO, rel))
  row <- tibble(pollster_id = pollster_id, url = url, source_page_url = source_page_url %||% "", path = rel,
                sha256 = digest::digest(body, "sha256", serialize = FALSE), bytes = as.character(length(body)),
                fetched_at = now_iso(), published_at = published_at %||% "")
  line <- str_c(str_c(csv_quote(unlist(row)), collapse = ","), "\r\n")
  if (!file.exists(MANIFEST)) line <- str_c(str_c(MANIFEST_COLS, collapse = ","), "\r\n", line)
  con <- file(MANIFEST, open = "ab"); writeBin(charToRaw(enc2utf8(line)), con); close(con)
  row
}

# ---------------------------------------------------------------- fuzzy month names

# Ratcliff-Obershelp similarity of two short strings: twice the matched characters over the total length, where
# matches are found by taking the longest common block and recursing on either side of it
similarity <- function(a, b) {
  A <- str_split_1(a, ""); B <- str_split_1(b, "")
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

MONTHS <- set_names(1:12, str_to_lower(month.name))
MONTHS <- c(MONTHS, set_names(1:12, str_sub(names(MONTHS), 1, 3)), sept = 9L)

# month number for a word, tolerating typos ('Match 2026'): the closest full or 4-letter name scoring 0.75+,
# the alphabetically later one on a tie
month_of <- function(word) {
  if (word %in% names(MONTHS)) return(MONTHS[[word]])
  if (str_length(word) < 4) return(NA_integer_)
  tibble(name = names(MONTHS)) %>%
    filter(str_length(name) > 3) %>%
    mutate(score = map_dbl(name, ~ similarity(word, .x))) %>%
    filter(score >= 0.75) %>%
    arrange(desc(score), desc(byte_rank(name))) %>%
    pull(name) %>%
    first() %>%
    { if (is.na(.)) NA_integer_ else MONTHS[[.]] }
}

# ---------------------------------------------------------------- dates

# '6 - 9 November 2026', '31 October - 1 November 2026', '4th November 2026', '28th-29th October 2026'
# -> list(start, end) Dates; NULL when there are no dates
parse_fieldwork <- function(text, default_year = NA) {
  tokens <- text %>%
    str_replace_all("[–—]", "-") %>%
    str_to_lower() %>%
    str_match_all("\\b(\\d{1,2})(?:st|nd|rd|th)?\\b|\\b([a-z]{3,9})\\b|\\b(\\d{4})\\b") %>%
    pluck(1)
  if (!nrow(tokens)) return(NULL)
  # days in order; a month name applies to the days before it that have none yet, and a year likewise
  day <- integer(0); mon <- integer(0); yr <- integer(0)
  for (i in seq_len(nrow(tokens))) {
    d <- tokens[i, 2]; w <- tokens[i, 3]; y <- tokens[i, 4]
    if (!is.na(d)) { day <- c(day, as.integer(d)); mon <- c(mon, NA); yr <- c(yr, NA) }
    else if (!is.na(w) && length(day) && !is.na(month_of(w))) mon[is.na(mon)] <- month_of(w)
    else if (!is.na(y) && length(day)) yr[is.na(yr)] <- as.integer(y)
  }
  keep <- !is.na(mon)
  if (!any(keep)) return(NULL)
  day <- day[keep]; mon <- mon[keep]; yr <- coalesce(yr[keep], as.integer(default_year))
  n <- length(day)
  ymd <- function(y, m, d) as.Date(sprintf("%04d-%02d-%02d", y, m, d))
  s <- ymd(yr[1], mon[1], day[1])
  e <- ymd(yr[n], mon[n], day[n])
  if (is.na(s) || is.na(e)) stop(sprintf("bad date in %s", text))
  if (s > e && mon[1] == mon[n] && yr[1] == yr[n]) {        # 'Thursday 30th to Wednesday 5th November': month left off the start
    s <- if (mon[1] == 1) ymd(yr[1] - 1, 12, day[1]) else ymd(yr[1], mon[1] - 1, day[1])
  } else if (s > e) s <- ymd(yr[1] - 1, mon[1], day[1])     # '30 December - 2 January 2027'
  list(start = s, end = e)
}

# ---------------------------------------------------------------- codes

PARTY_RULES <- tribble(
  ~pattern, ~code,
  "restore britain", "RB",
  "^your party", "YP",
  "^reform|^ref\\b|^rfm$", "REF",
  "^conservative|^con\\b|^cons\\b|^conservatives$", "CON",
  "^labour|^lab\\b", "LAB",
  "^lib(eral)? ?dem|^liberal democrat|^ld$", "LD",
  "green|^grn$", "GRN",
  "scottish national|^snp", "SNP",
  "plaid|^pc$", "PC",
  "don.?t know|undecided|not sure|unsure|^dk$", "DK",
  "would not vote|wouldn.?t vote|will not vote|not vote|did not vote", "WNV",
  "refus|prefer not|pnts", "REFUSED",
  str_c("other|another|independent|^oth$|ukip|uk independence|social democratic|workers party|",
        "alba|heritage|trade unionist|yorkshire|rejoin|^liberal$"), "OTH")

# party code for an option label: the first rule that matches, NA if none
# Called once per crosstab cell with the same few hundred labels, so answers are cached by label.
PARTY_CACHE <- new.env(hash = TRUE)
party_code1 <- function(label) {
  if (is.null(label) || is.na(label)) return(NA_character_)
  label <- as.character(label)
  key <- paste0("_", label)                       # an environment can't take "" as a name
  PARTY_CACHE[[key]] %||% {
    s <- str_to_lower(trim(label))
    hit <- detect_index(PARTY_RULES$pattern, ~ str_detect(s, .x))
    PARTY_CACHE[[key]] <- if (hit) PARTY_RULES$code[hit] else NA_character_
  }
}
party_code <- function(labels) map_chr(labels, party_code1)

# ---------------------------------------------------------------- spreadsheets
# A small xlsx reader working straight from the sheet XML, so every cell's stored value and type come
# through untouched (readxl guesses column types). A worksheet comes back as three matrices:
#   type: "" empty, "s" text, "i" whole number, "f" decimal number, "b" logical, "d" date-time
#   str:  the value as text ("3", "0.25", "True", "2026-01-31 00:00:00"; NA when empty)
#   num:  the value of numbers (NA otherwise)
# Numbers are parsed with jsonlite (the C library's strtod), because R's own parser can be one bit
# out on 17-digit decimals and that shows in the weighted counts.

suppressPackageStartupMessages(library(xml2))

DATE_BUILTIN <- c(14:22, 45:47)
is_date_format <- function(fmt) {
  fmt %>%
    str_remove(";.*$") %>%
    str_remove_all('".*?"|\\[(?!hh?\\]|mm?\\]|ss?\\])[^\\]]*\\]') %>%
    str_detect("(?<![_\\\\])[dmhysDMHYS]")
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
  fix <- function(xp) if (length(uri)) xp else str_remove_all(xp, fixed("x:"))
  list(doc = doc, ns = c(nsv, ns[names(ns) != "d1"]), fix = fix,
       all = function(node, xp) xml_find_all(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       chr = function(node, xp) xml_find_chr(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       num = function(node, xp) xml_find_num(node, fix(xp), c(nsv, ns[names(ns) != "d1"])),
       first = function(node, xp) xml_find_first(node, fix(xp), c(nsv, ns[names(ns) != "d1"])))
}

col_number <- function(letters) {
  map_dbl(letters, ~ reduce(utf8ToInt(.x) - 64, function(n, d) n * 26 + d, .init = 0))
}

# open a workbook: sheet names and where each sheet's XML lives (unzipped to a temp folder)
xl_open <- function(path) {
  dir <- tempfile("xl"); dir.create(dir)
  utils::unzip(path, exdir = dir)
  f <- function(...) file.path(dir, ...)
  W <- xml_part(f("xl", "workbook.xml"))
  sh <- W$all(W$doc, "//x:sheets/x:sheet")
  # sheet links in the transitional namespace only ('strict' OOXML files have no sheets we can read)
  rid <- if (length(sh)) xml_attr(sh, "r:id", ns = c(r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships")) else character(0)
  R <- xml_part(f("xl", "_rels", "workbook.xml.rels"))
  rl <- xml_find_all(R$doc, "//*[local-name()='Relationship']")
  target <- xml_attr(rl, "Target")[match(rid, xml_attr(rl, "Id"))]
  target <- case_when(str_starts(target, "/") ~ str_remove(target, "^/"), .default = file.path("xl", target)) %>%
    map_chr(function(t) {                                 # resolve "dir/../"
      while (str_detect(t, "[^/]+/\\.\\./")) t <- str_remove(t, "[^/]+/\\.\\./")
      t
    })
  ok <- !is.na(rid) & !is.na(target) & file.exists(f(target))
  pr <- W$first(W$doc, "//x:workbookPr")
  d1904 <- !is.na(pr) && str_to_lower(xml_attr(pr, "date1904", default = "false")) %in% c("1", "true")
  # shared strings: plain text plus rich-text runs (not phonetic runs), with the 'x005F_' escape dropped
  ss <- character(0)
  sst <- list.files(f("xl"), "^sharedStrings\\.xml$", ignore.case = TRUE, full.names = TRUE)
  if (length(sst)) {
    S <- xml_part(sst[1])
    si <- S$all(S$doc, "//x:si")
    ss <- if (length(si)) S$chr(si, "string(./x:t)") else character(0)
    rich <- if (length(si)) which(S$num(si, "count(./x:r)") > 0) else integer(0)
    ss[rich] <- map_chr(rich, ~ str_c(xml_text(S$all(si[[.x]], "./x:t|./x:r/x:t")), collapse = ""))
    ss <- str_remove_all(ss, fixed("x005F_"))
  }
  # styles whose number format is a date
  dates <- integer(0)
  if (file.exists(f("xl", "styles.xml"))) {
    St <- xml_part(f("xl", "styles.xml"))
    nf <- St$all(St$doc, "//x:numFmts/x:numFmt")
    custom <- set_names(xml_attr(nf, "formatCode"), xml_attr(nf, "numFmtId"))
    xf <- St$all(St$doc, "//x:cellXfs/x:xf")
    id <- xml_attr(xf, "numFmtId", default = "0")
    fmt <- if_else(id %in% names(custom), custom[id], BUILTIN_CODES[id])
    dates <- which(map_lgl(fmt, ~ !is.na(.x) && is_date_format(.x))) - 1L
  }
  list(path = path, dir = dir, sheets = xml_attr(sh, "name")[ok], targets = target[ok],
       strings = ss, date_styles = dates, date1904 = d1904)
}

excel_datetime <- function(v, date1904) {
  day <- floor(v); frac <- v - day
  ms <- round_to(frac * 86400 * 1000)
  is_time <- v >= 0 & v < 1 & ms < 86400000
  if (!date1904) day <- day + if_else(v > 0 & v < 60, 1, 0)   # Excel's phantom 29 Feb 1900
  base <- if (date1904) as.POSIXct("1904-01-01", tz = "UTC") else as.POSIXct("1899-12-30", tz = "UTC")
  t <- base + day * 86400 + ms / 1000
  out <- format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  us <- (ms %% 1000) * 1000
  out <- if_else(us > 0, sprintf("%s.%06d", out, as.integer(us)), out)
  out[is_time] <- str_remove(out[is_time], "^\\S+ ")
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
    m <- str_match(dim, "^\\$?([A-Z]+)\\$?(\\d+)(?::\\$?([A-Z]+)\\$?(\\d+))?$")
    if (!is.na(m[1])) {
      max_col <- col_number(coalesce(m[4], m[2]))
      max_row <- as.numeric(coalesce(m[5], m[3]))
    }
  }
  rows <- P$all(doc, "//x:sheetData/x:row")
  rr <- xml_attr(rows, "r")
  rn <- suppressWarnings(as.numeric(rr))
  if (anyNA(rn)) { prev <- 0; for (i in seq_along(rn)) { if (is.na(rn[i])) rn[i] <- prev + 1; prev <- rn[i] } }
  keep_row <- rn > c(0, cummax(rn)[-length(rn)])      # rows that go backwards are skipped
  cells <- P$all(doc, "//x:sheetData/x:row/x:c")      # document order, row by row
  ncell <- if (length(rows)) P$num(rows, "count(./x:c)") else numeric(0)
  crow <- rep(rn, ncell); ckeep <- rep(keep_row, ncell)
  ref <- xml_attr(cells, "r")
  cl <- str_remove_all(ref, "[$0-9]"); ul <- unique(cl)
  ccol <- col_number(ul)[match(cl, ul)]
  if (anyNA(ref)) {                                   # cells without a reference follow the previous one
    pos <- list_c(map(ncell[ncell > 0], seq_len))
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
    isf <- str_detect(v[k], "[.eE]")
    x <- parse_num_text(v[k])
    dt <- s[k] %in% book$date_styles
    tt <- case_when(dt ~ "d", isf ~ "f", .default = "i")
    sv <- v[k] %>%
      str_remove("^\\+") %>%
      str_replace("^(-?)0+(?=\\d)", "\\1")
    if (any(isf & !dt)) sv[isf & !dt] <- num_str(x[isf & !dt])
    if (any(dt)) sv[dt] <- excel_datetime(x[dt], book$date1904)
    type[idx[k, , drop = FALSE]] <- tt; str[idx[k, , drop = FALSE]] <- sv
    num[idx[k, , drop = FALSE]] <- if_else(dt, NA, x)
  }
  k <- which(use & t == "s")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "s"; str[idx[k, , drop = FALSE]] <- book$strings[as.integer(v[k]) + 1] }
  k <- which(use & t %in% c("str", "e"))
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "s"; str[idx[k, , drop = FALSE]] <- v[k] }
  k <- which(use & t == "b")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "b"; str[idx[k, , drop = FALSE]] <- if_else(as.integer(v[k]) != 0, "True", "False") }
  k <- which(use & t == "inlineStr")
  if (length(k)) {
    txt <- map_chr(k, function(i) {
      is <- P$first(cells[[i]], "./x:is")
      if (inherits(is, "xml_missing")) NA_character_ else str_c(xml_text(P$all(is, "./x:t|./x:r/x:t")), collapse = "")
    })
    ok <- !is.na(txt)
    type[idx[k[ok], , drop = FALSE]] <- "s"; str[idx[k[ok], , drop = FALSE]] <- txt[ok]
  }
  k <- which(use & t == "d")
  if (length(k)) { type[idx[k, , drop = FALSE]] <- "d"; str[idx[k, , drop = FALSE]] <- str_replace(str_remove(v[k], "Z$"), "T", " ") }
  list(type = type, str = str, num = num, name = sheet)
}

xl_close <- function(book) unlink(book$dir, recursive = TRUE)

# ---------------------------------------------------------------- cell values

# stri_trim_both is what str_trim() calls; going direct skips str_trim's argument check, which walks the call
# stack and is slow when trim() runs once per cell deep inside map()
trim <- function(s) stringi::stri_trim_both(s)

# text -> number for a trimmed cell: plain decimals and exponents ('12', '-.5', '3e2'), NA otherwise
parse_float <- function(s) {
  out <- rep(NA_real_, length(s))
  ok <- !is.na(s) & str_detect(s, "^[+-]?(\\d+\\.?\\d*|\\.\\d+)([eE][+-]?\\d+)?$")
  out[ok] <- s[ok] %>%
    str_remove("^\\+") %>%
    str_replace("^(-?)\\.", "\\10.") %>%
    str_replace("\\.([eE]|$)", ".0\\1") %>%
    str_replace("^(-?)0+(?=\\d)", "\\1") %>%
    parse_num_text()
  out
}

# cells (given as type, str, num) as numbers: numbers as they are, TRUE/FALSE as 1/0, and text with commas and
# % signs dropped ('-' and '*', which pollsters use for zero, as 0)
cell_num <- function(type, str, num) {
  text <- str_remove_all(trim(str), "[,%]")
  case_when(type %in% c("i", "f") ~ num,
            type == "b" ~ if_else(str == "True", 1, 0),
            type == "s" & str != "" & text %in% c("-", "*") ~ 0,
            type == "s" & str != "" ~ parse_float(text),
            TRUE ~ NA_real_)
}
# cell text, 'None' when empty
cell_str <- function(type, str) if_else(type == "", "None", str)
# a cell with something in it (not empty, not empty text)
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

# set a field of a record, keeping NULL as a value (written as JSON null) rather than dropping the field
set_field <- function(l, name, value) list_modify(l, !!name := value)
# NA or nothing -> NULL (JSON null)
or_null <- function(x) if (length(x) == 0 || (length(x) == 1 && is.na(x))) NULL else x

# ---------------------------------------------------------------- codes for crossbreaks

# a crossbreak group heading -> a standard variable name ('Gender' -> 'sex', '2024 GE vote' -> 'ge2024', ...)
break_var_std <- function(group) {
  g <- str_to_lower(trim(if (is.null(group) || is.na(group)) "" else group))
  case_when(
    g %in% c("", "total", "all") ~ "total",
    g %in% c("gender", "sex") ~ "sex",
    str_starts(g, "age") ~ "age",
    str_detect(g, fixed("2024")) ~ "ge2024",
    str_detect(g, fixed("2019")) ~ "ge2019",
    str_detect(g, fixed("eu")) ~ "euref",
    str_detect(g, fixed("region")) ~ "region",
    str_detect(g, "country|nation") ~ "nation",
    str_detect(g, "headline|voting intention") ~ "current_vi",
    TRUE ~ g %>% str_replace_all("[^a-z0-9]+", "_") %>% str_remove_all("^_+|_+$"))
}

# a crossbreak column -> a standard code: 'total', 'sex:female', 'age:18-24', 'ge2024:LAB', ...
# cached by group and label, like party_code1 (only for plain strings, so NULL / NA never share a key with text)
BREAK_CACHE <- new.env(hash = TRUE)
break_std <- function(group, label) {
  plain <- is.character(group) && is.character(label) && length(group) == 1 && length(label) == 1 &&
    !is.na(group) && !is.na(label)
  if (!plain) return(break_std_(group, label))
  key <- paste0(group, "\r", label)
  BREAK_CACHE[[key]] %||% (BREAK_CACHE[[key]] <- break_std_(group, label))
}
break_std_ <- function(group, label) {
  v <- break_var_std(group)
  l <- str_to_lower(trim(label))
  if (v == "total") return("total")
  if (v %in% c("ge2024", "ge2019", "current_vi")) return(str_c(v, ":", coalesce(party_code1(trim(label)), l)))
  if (v == "sex") return(str_c("sex:", case_when(str_starts(l, "m") ~ "male", str_starts(l, "f|w") ~ "female", TRUE ~ l)))
  str_c(v, ":", l)
}

# ---------------------------------------------------------------- grid sheets

N_ROW_NAMES <- c("unweighted n", "filtered n", "weighted n", "unweighted base", "weighted base")
STOP_ROWS <- c("weight", "return to index")

# A crosstab sheet laid out as a grid: a group row, a label row ('All'/'Total' in column 2-4), optional 'Base'
# rows, option rows (proportions, each optionally followed by an unlabelled count row), 'Unweighted N' / 'Weight'
# rows. Proportions come back as percentages. The rows are walked in order because a row's meaning depends on the
# one before it (a count row belongs to the option above).
parse_grid <- function(S) {
  nr <- nrow(S$type); nc0 <- ncol(S$type)
  hit <- NULL
  for (i in seq_len(nr)) {
    for (c in 2:4) if (c <= nc0 && trim(cell_str(S$type[i, c], S$str[i, c])) %in% c("All", "Total")) { hit <- c(i, c); break }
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
  ncol_ <- max(which(lf))                          # last filled column of the label row
  groups <- character(0); cur <- "Total"
  for (c in 2:ncol_) {
    g_t <- if (li > 1 && c <= W) S$type[li - 1, c] else ""
    g_s <- if (li > 1 && c <= W) S$str[li - 1, c] else NA
    if (cell_filled(g_t, g_s)) cur <- trim(g_s)
    groups <- c(groups, if (c > 2) cur else "Total")
  }
  cols <- map(2:ncol_, ~ list(break_var = groups[.x - 1], break_label = trim(cell_str(S$type[li, .x], S$str[li, .x]))))
  hrows <- if (li - 2 >= 1) seq_len(li - 2) else if (li == 1) seq_len(nr - 1) else integer(0)
  # text cells above the header rows, in reading order (transposed so the matrices read row by row)
  hdr_type <- t(S$type[hrows, , drop = FALSE]); hdr_str <- t(S$str[hrows, , drop = FALSE])
  header_text <- trim(hdr_str[hdr_type == "s"]) %>% discard(~ .x == "")
  out <- list(header_text = header_text, columns = cols, bases = list(), options = list(),
              n_unweighted = NULL, n_weighted = NULL, weight_name = NULL)
  vcols <- 2:ncol_
  rowvals <- function(i) { r <- sheet_row(S, i, ncol_); cell_num(r$type[vcols], r$str[vcols], r$num[vcols]) }
  i <- li + 1
  while (i <= nr) {
    t0 <- S$type[i, 1]; s0 <- S$str[i, 1]
    key <- if (t0 == "") "" else str_to_lower(trim(s0))
    if (key %in% STOP_ROWS) {
      if (key == "weight") out <- set_field(out, "weight_name", cell_value(S, i, 2))
      break
    }
    if (str_starts(key, "base")) {
      vals <- rowvals(i)
      out$bases[[length(out$bases) + 1]] <- list(text = trim(s0), values = vals)
      if (str_detect(key, "unweighted")) out$n_unweighted <- vals
      else if (str_detect(key, "weighted")) out$n_weighted <- vals
    } else if (key %in% N_ROW_NAMES) {
      vals <- rowvals(i)
      if (str_detect(key, "unweighted")) out$n_unweighted <- vals else out$n_weighted <- vals
    } else if (cell_filled(t0, s0) && any(!is.na(vals <- rowvals(i)))) {
      opt <- list(label = trim(s0), pct = if_else(is.na(vals), NA, round_to(vals * 100, 4)), count = NULL)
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

# options + long results records from a parsed grid: one option per row, one result per option x column
grid_to_records <- function(poll_id, question_ref, table_base, grid) {
  options <- imap(grid$options, function(o, pos) {
    list(poll_id = poll_id, question_ref = question_ref, position = pos, label = o$label,
         party_code = or_null(party_code1(o$label)))
  })
  results <- grid$options %>%
    map(function(o) {
      code <- or_null(party_code1(o$label))
      imap(grid$columns, function(col, ci) {
        p <- if (ci <= length(o$pct)) o$pct[ci] else NA
        if (is.na(p)) return(NULL)
        list(poll_id = poll_id, question_ref = question_ref, table_base = table_base,
             break_var = col$break_var, break_label = col$break_label, break_std = break_std(col$break_var, col$break_label),
             option_label = o$label, party_code = code, pct = p,
             n_weighted = if (length(o$count)) or_null(o$count[ci]),
             n_unweighted_col = if (length(grid$n_unweighted)) or_null(grid$n_unweighted[ci]),
             n_weighted_col = if (length(grid$n_weighted)) or_null(grid$n_weighted[ci]))
      }) %>% compact()
    }) %>%
    list_flatten()
  list(options = options, results = results)
}

# Total-column shares of the headline table by party code (others summed). A party whose figures are all blank or
# zero stays the integer 0.
headline_from_grid <- function(grid, label_map = NULL) {
  grid$options %>%
    map(~ list(code = label_map[[.x$label]] %||% party_code1(.x$label), pct = .x$pct[1])) %>%
    discard(~ is.na(.x$code) || .x$code %in% c("DK", "WNV", "REFUSED")) %>%
    reduce(function(out, o) {
      add <- if (is.na(o$pct) || o$pct == 0) 0L else o$pct
      prev <- out[[o$code]] %||% 0L
      out[[o$code]] <- if (is.integer(prev) && is.integer(add)) 0L else round_to(prev + add, 4)
      out
    }, .init = list())
}

# every filled cell of a sheet as a tibble (row, col, type, str), in reading order
filled_cells <- function(S) {
  which(cell_filled(S$type, S$str), arr.ind = TRUE) %>%
    as_tibble() %>%
    arrange(row, col) %>%
    mutate(type = S$type[cbind(row, col)], str = S$str[cbind(row, col)])
}

# key/value pairs from a cover sheet (first filled cell -> next filled cell, as a cell value), plus
# every string kept verbatim
cover_lookup <- function(S) {
  cells <- filled_cells(S)
  texts <- cells %>%
    filter(type == "s") %>%
    mutate(text = trim(str)) %>%
    filter(text != "") %>%
    pull(text)
  pairs <- cells %>%
    filter(n() >= 2, first(type) == "s", .by = row) %>%
    summarise(key = first(str) %>% trim() %>% str_remove(":+$") %>% trim() %>% str_to_lower(), col = nth(col, 2), .by = row)
  kv <- reduce2(pairs$key, map2(pairs$row, pairs$col, ~ cell_value(S, .x, .y)), set_field, .init = list())
  list(kv = kv, texts = texts)
}
# the value of the first key starting with prefix
kv_first <- function(kv, prefix) kv[str_starts(names(kv) %||% character(0), fixed(prefix))] %>% pluck(1)
# a value as text in notes: None, True/False, numbers as num_str()
value_text <- function(v) if (is.null(v)) "None" else if (is.logical(v)) (if (v) "True" else "False") else if (is.double(v)) num_str(v) else as.character(v)

# the first text matching a pattern (case ignored), or NULL
find_text <- function(texts, pattern) texts[str_detect(texts, regex(pattern, ignore_case = TRUE))] %>% pluck(1)

new_poll <- function(pollster_id, ...) {
  list(poll_id = NULL, pollster_id = pollster_id, client = NULL, commissioner_type = "self",
       poll_type = "standard_vi", fieldwork_start = NULL, fieldwork_end = NULL,
       published_date = NULL, geography_sampled = "GB", geography_vi_base = "GB",
       mode = "online_panel", panel_provider = NULL, sample_size_total = NULL,
       sample_size_vi_unweighted = NULL, sample_size_vi_weighted = NULL, pooled_waves = FALSE,
       weighting_text = NULL, turnout_text = NULL, dk_text = NULL, headline_table_ref = NULL,
       headline_definition_text = NULL, headline_method = "direct", methodology_text = NULL,
       bpc_statement = NULL, source_page_url = NULL, tables_url = NULL, raw_file = NULL,
       raw_sha256 = NULL, scraped_at = now_iso(), scraper = NULL, extraction_status = "auto",
       notes = NULL, series = pollster_id, fieldwork_text = NULL, weighted = TRUE) %>%
    list_modify(...)
}

# ---------------------------------------------------------------- date checks and manual overrides

# Catch year errors in fieldwork dates against the publication date, and fix them with a note:
# fieldwork after publication -> back a year; >150 days before -> forward (unless fix_old = FALSE)
sanity_dates <- function(poll, fix_old = TRUE) {
  pub <- poll$published_date
  if (is.null(pub) || !nzchar(pub) || is.null(poll$fieldwork_end)) return(poll)
  pub <- as.Date(str_sub(pub, 1, 10))
  fs <- as.Date(poll$fieldwork_start); fe <- as.Date(poll$fieldwork_end)
  # both dates moved by whole years (by 365 days a year if that lands on a 29 February that doesn't exist)
  shift <- function(k) {
    moved <- c(fs, fe) + years(k)
    if (anyNA(moved)) c(fs, fe) + 365 * k else moved
  }
  new <- NULL
  if (fe > pub + 1) {
    new <- shift(-1)
  } else if (fix_old && fe < pub - 150) {
    k <- year(pub) - year(fe)
    new <- if (shift(k)[2] <= pub + 1) shift(k) else shift(k - 1)
  }
  if (is.null(new)) return(poll)
  note <- sprintf("Fieldwork dates corrected from %s..%s to %s..%s (inconsistent with publication/upload date %s).",
                  iso(fs), iso(fe), iso(new[1]), iso(new[2]), iso(pub))
  poll$notes <- trim(str_c(poll$notes %||% "", " ", note))
  poll$fieldwork_start <- iso(new[1]); poll$fieldwork_end <- iso(new[2])
  poll$poll_id <- str_c(poll$pollster_id, "-", iso(new[2]), str_remove(poll$poll_id, "^.*?-\\d{4}-\\d{2}-\\d{2}"))
  poll$date_corrected <- TRUE
  poll
}

OVERRIDES <- file.path(REPO, "registry", "overrides.csv")

# hand corrections from registry/overrides.csv, matched on tables_url; each is noted
apply_overrides <- function(poll) {
  if (!file.exists(OVERRIDES)) return(poll)
  read_chr(OVERRIDES) %>%
    filter(tables_url == poll$tables_url) %>%
    transpose() %>%
    reduce(function(poll, ov) {
      old <- value_text(poll[[ov$field]])
      poll[[ov$field]] <- ov$value
      poll$notes <- trim(str_c(poll$notes %||% "", sprintf(" Override %s: %s -> %s (%s).", ov$field, old, ov$value, ov$reason)))
      if (ov$field == "fieldwork_end")
        poll$poll_id <- str_c(poll$pollster_id, "-", ov$value, str_remove(poll$poll_id, "^.*?-\\d{4}-\\d{2}-\\d{2}"))
      poll$overridden <- TRUE
      poll
    }, .init = poll)
}

# ---------------------------------------------------------------- stacked tables (one sheet, many tables)

N_NAMES_RX <- "(?i)^(unweighted|weighted)( total| n| row| base)?(\\n)?$|^base: total(\\n)?$"
STOP_RX <- "(?i)^(weight:|filter:|back to toc|return to index)"
REGIONS <- c("london", "north east", "north west", "yorkshire and the humber", "east midlands",
             "west midlands", "east of england", "east england", "south east", "south west", "scotland",
             "wales", "northern ireland", "north", "midlands", "south")

guess_group <- function(label) {
  l <- str_to_lower(label)
  case_when(
    l == "total" ~ "Total",
    l %in% c("male", "female", "men", "women") ~ "Gender",
    str_detect(l, "\\d+\\s*(-|to)\\s*\\d+|\\d+\\+|aged") && !str_detect(l, "£") ~ "Age",
    str_detect(l, "£|income") ~ "Income",
    l %in% REGIONS ~ "Region",
    party_code1(label) %in% c("CON", "LAB", "LD", "REF", "GRN", "SNP", "PC", "OTH", "RB", "YP") ~ "Party (unlabelled)",
    .default = "Crossbreak")
}

# Split a sheet holding many crosstabs into tables (Survation, BMG/WinCross, Freshwater layouts).
# is_title(S, i) says whether row i starts a table. Returns a list of tables:
# list(title, texts, label_col, columns, n_unweighted, n_weighted, options = list(list(label, pct, count)))
parse_stacked <- function(S, is_title, headerless_total_col = NULL) {
  nr <- nrow(S$type); W <- ncol(S$type)
  starts <- which(map_lgl(seq_len(nr), ~ isTRUE(is_title(S, .x))))
  is_s <- S$type == "s"
  strip_s <- matrix("", nr, W); strip_s[is_s] <- trim(S$str[is_s])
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
    title <- trim(cell_str(B$type[1, f0[1]], B$str[1, f0[1]]))
    ti <- which(apply(bis_s & bs == "Total", 1, any))[1]
    if (is.na(ti) && !is.null(headerless_total_col)) {
      # no column-header row at all (Freshwater, Jan 2026): first value column is Total, the rest unlabelled
      htc <- headerless_total_col + 1
      synth_t <- rep("", W); synth_s <- rep(NA_character_, W)
      synth_t[htc] <- "s"; synth_s[htc] <- "Total"
      if (htc < W) for (j in (htc + 1):W) if (nrow(B$type) > 1 && any(bnum[-1, j])) { synth_t[j] <- "s"; synth_s[j] <- sprintf("Unlabelled column %d", j - 1) }
      ins <- function(m, row) rbind(m[1, , drop = FALSE], row, m[-1, , drop = FALSE])
      B <- list(type = ins(B$type, synth_t), str = ins(B$str, synth_s), num = ins(B$num, rep(NA_real_, W)), name = B$name)
      bis_s <- B$type == "s"; bs <- matrix("", nrow(B$type), W); bs[bis_s] <- trim(B$str[bis_s])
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
      labels <- set_names(c("Total", bs[ti + 1, lj]), c(tc, lj))
    } else {
      grow <- if (ti > 1 && length(later(ti - 1))) ti - 1 else NA
      li <- ti
      lj <- c(tc, later(ti))
      labels <- set_names(bs[ti, lj], lj)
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
              columns = map(as.character(cols), ~ list(break_var = if (!is.na(grow)) groups[[.x]] else guess_group(labels[[.x]]),
                                                       break_label = labels[[.x]])),
              n_unweighted = NULL, n_weighted = NULL, options = list())
    last <- ""
    for (i in body) {
      lt <- B$type[i, lc]; ls <- B$str[i, lc]
      lab <- NULL
      if (lt %in% c("i", "f", "b")) {
        x <- if (lt == "b") (if (ls == "True") 1 else 0) else B$num[i, lc]
        lab <- if (x == round(x)) sprintf("%.0f", x) else num_str(x)
      } else if (lt == "s") lab <- trim(ls)
      else if (lt == "d") lab <- ls
      truthy_lab <- !is.null(lab) && nzchar(lab)
      if (lt %in% c("s", "i", "f", "b") && !is.null(lab) && str_detect(lab, STOP_RX)) {
        t$texts <- c(t$texts, lab)
        if (str_detect(str_to_lower(lab), "^(back|return)")) break
        next
      }
      vt <- B$type[i, cols]; vs <- B$str[i, cols]; vn <- B$num[i, cols]
      if (truthy_lab && str_detect(lab, N_NAMES_RX)) {
        nums <- cell_num(vt, vs, vn)
        if (str_starts(str_to_lower(lab), "unweighted")) t$n_unweighted <- nums else t$n_weighted <- nums
        last <- "n"; next
      }
      if (truthy_lab && str_starts(str_to_lower(lab), "base")) { t$texts <- c(t$texts, lab); next }
      if (truthy_lab && any(bnum[i, cols])) {
        nums <- cell_num(vt, vs, vn)
        o <- list(label = lab, pct = NULL, count = NULL)
        if (all(is.na(nums) | nums <= 1)) o$pct <- if_else(is.na(nums), NA, round_to(nums * 100, 4)) else o$count <- nums
        t$options[[length(t$options) + 1]] <- o
        last <- "opt"; next
      }
      if (!truthy_lab && last == "opt" && any(vt %in% c("i", "f", "b"))) {
        nums <- cell_num(vt, vs, vn)
        o <- t$options[[length(t$options)]]
        if (is.null(o$pct) && all(is.na(nums) | nums <= 1)) { o$pct <- if_else(is.na(nums), NA, round_to(nums * 100, 4)); t$options[[length(t$options)]] <- o }
        last <- "pct"
      }
    }
    for (m in seq_along(t$options)) {                # counts only (no proportion row): from the weighted base
      o <- t$options[[m]]
      if (is.null(o$pct) && length(o$count) && length(t$n_weighted)) {
        n <- min(length(o$count), length(t$n_weighted)); c_ <- o$count[seq_len(n)]; w <- t$n_weighted[seq_len(n)]
        o$pct <- if_else(!is.na(c_) & !is.na(w) & w != 0, round_to(c_ / w * 100, 4), NA)
        t$options[[m]] <- o
      }
    }
    tables[[length(tables) + 1]] <- t
  }
  tables
}

stacked_to_records <- function(poll_id, question_ref, stage, t) {
  g <- list(columns = t$columns, n_unweighted = t$n_unweighted, n_weighted = t$n_weighted,
            options = map(t$options, ~ list(label = .x$label, pct = .x$pct %||% numeric(0), count = .x$count)))
  grid_to_records(poll_id, question_ref, stage, g)
}

# every filled cell in reading order, as R values (for cover sheets laid out side by side)
sheet_cells <- function(S) {
  cells <- filled_cells(S)
  map2(cells$row, cells$col, ~ cell_value(S, .x, .y))
}

# ---------------------------------------------------------------- per-poll JSON and crosstab files

write_extracted <- function(d) {
  dir <- file.path(EXTRACTED, d$poll$pollster_id)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(dir, str_c(d$poll$poll_id, ".json"))
  save_json(d, f, indent = 1)
  f
}

CROSSTABS <- outp("crosstabs")
CROSSTAB_COLS <- c("poll_id", "question_ref", "table_base", "break_var", "break_label", "break_std", "option_label",
                   "party_code", "pct", "n_weighted", "n_unweighted_col", "n_weighted_col")
# outputs/crosstabs/<pollster>_<year>.csv for each poll id
crosstab_file <- function(poll_id) {
  m <- str_match(poll_id, "^(.+?)-(\\d{4})-\\d{2}-\\d{2}")
  file.path(CROSSTABS, sprintf("%s_%s.csv", m[, 2], m[, 3]))
}

# ---------------------------------------------------------------- small helpers for scrapers

# a value that is there: not NULL, NA, "", 0 or FALSE
has_value <- function(v) !(is.null(v) || (length(v) == 1 && (is.na(v) || (is.character(v) && !nzchar(v)) ||
                                                            (is.numeric(v) && v == 0) || (is.logical(v) && !v))))
kv_get <- function(kv, key) if (key %in% names(kv)) kv[[key]] else NULL

# a single cell value (NULL, string, number, logical) as a number, or NA
value_num <- function(v) {
  if (is.null(v)) return(NA_real_)
  if (is.logical(v)) return(if (v) 1 else 0)
  if (is.numeric(v)) return(as.numeric(v))
  cell_num("s", as.character(v), NA_real_)
}

# a whole number, or NULL for missing or zero
int_or_null <- function(v) {
  x <- trunc(value_num(v))
  if (is.na(x) || x == 0) NULL else as.integer(x)
}

html_unescape <- function(s) {
  if (!str_detect(s, fixed("&"))) return(s)
  str_c("<html><body><p>", str_replace_all(s, fixed("<"), "&lt;"), "</p></body></html>") %>%
    enc2utf8() %>%
    charToRaw() %>%
    read_html(encoding = "UTF-8") %>%
    xml_text()
}

# all matches of capture group 1 (or of the whole pattern if it has no groups)
regex_all <- function(rx, text) {
  m <- str_match_all(text, rx)[[1]]
  if (ncol(m) > 1) replace_na(m[, 2], "") else m[, 1]
}

basename_url <- function(u) str_extract(u, "[^/]*$")

# every item from a paged WordPress API listing; url_for_page(n) gives page n's address
wp_items <- function(url_for_page) {
  url_for_page <- as_mapper(url_for_page)
  page <- 1; items <- list()
  repeat {
    r <- http_get(url_for_page(page))
    batch <- tryCatch(resp_body_json(r), error = function(e) NULL)
    if (!is.list(batch) || !length(batch) || !is.null(names(batch))) break
    items <- c(items, batch)
    pages <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages")))
    if (page >= coalesce(pages, 1L)) break
    page <- page + 1
  }
  items
}

# concatenate lists of records into one list (empty if there are none)
concat <- function(x) reduce(x, c, .init = list())

# fieldwork dates and sample size from a methodology sheet's "Fieldwork dates: ..." and "Sample: ..." lines;
# NULL without fieldwork dates
method_facts <- function(texts, published_at) {
  fw <- find_text(texts, "^Fieldwork dates")
  if (!has_value(fw)) return(NULL)
  fw <- str_remove(fw, regex("^Fieldwork dates:\\s*", ignore_case = TRUE))
  d <- parse_fieldwork(fw, default_year = as.integer(str_sub(published_at, 1, 4)))
  if (is.null(d)) stop(sprintf("no dates in %s", fw))
  samp <- find_text(texts, "^Sample:")
  n <- NULL
  if (has_value(samp)) {
    m <- str_extract(samp, "[\\d,]+")
    if (is.na(m)) stop("no sample size")
    n <- as.integer(str_remove_all(m, "\\D"))
  }
  list(fw = fw, start = d$start, end = d$end, sample_text = samp, n = n)
}

# headline shares from a table's options: each party's first-column share, summed where several options
# go to one party; don't know, would not vote and refused are left out
option_shares <- function(options) {
  reduce(options, function(acc, o) {
    code <- party_code1(o$label)
    if (is.na(code) || code %in% c("DK", "WNV", "REFUSED") || !length(o$pct)) return(acc)
    add <- if (is.na(o$pct[1]) || o$pct[1] == 0) 0L else o$pct[1]
    prev <- acc[[code]] %||% 0L
    acc[[code]] <- if (is.integer(prev) && is.integer(add)) 0L else round_to(prev + add, 4)
    acc
  }, .init = list())
}

# headline records from party -> share (a "\001" key is a party with no code)
headline_records <- function(poll_id, shares) {
  imap(shares, ~ list(poll_id = poll_id, party_code = if (.y == "\001") NULL else .y, pct_from_tables = .x)) %>%
    unname()
}

# ---------------------------------------------------------------- records -> CSV

# each JSON value as text: NULL -> "", TRUE -> "True", 2108 (double) -> "2108.0"
values_text <- function(v) {
  type <- map_chr(v, ~ if (is.null(.x) || (length(.x) == 1 && is.na(.x) && !is.nan(.x))) "null" else typeof(.x))
  out <- rep("", length(v))
  for (ty in c("double", "integer", "logical", "character")) {
    k <- type == ty
    if (any(k)) out[k] <- switch(ty,
                                 double = num_str(list_c(v[k])),
                                 logical = if_else(list_c(v[k]), "True", "False"),
                                 as.character(list_c(v[k])))
  }
  out
}

# list of named records -> tibble of strings; columns in order of first appearance unless given
records_df <- function(records, cols = NULL) {
  cols <- cols %||% unique(list_c(map(records, names)))
  map(set_names(cols), function(k) values_text(map(records, k))) %>%
    as_tibble()
}

write_records <- function(records, path, cols = NULL) {
  df <- records_df(records, cols)
  save_csv(df, path)
  invisible(df)
}

# crosstab rows into the per-pollster-year files; with replace_ids, rows for those polls are replaced
# and every other row in the touched files is kept
write_crosstabs <- function(rows, replace_ids = NULL) {
  dir.create(CROSSTABS, recursive = TRUE, showWarnings = FALSE)
  files <- map_chr(rows, ~ crosstab_file(.x$poll_id))
  touched <- unique(c(files, crosstab_file(replace_ids %||% character(0))))
  walk(touched, function(path) {
    keep <- if (!is.null(replace_ids) && file.exists(path)) {
      read_chr(path) %>%
        filter(!poll_id %in% replace_ids) %>%
        select(all_of(CROSSTAB_COLS))
    }
    bind_rows(keep, records_df(rows[files == path], CROSSTAB_COLS)) %>%
      save_csv(path)
  })
  length(touched)
}

# ---------------------------------------------------------------- PDFs

# Text of each page from pdftools (layout mode), runs of spaces collapsed and blank lines dropped,
# so a table row reads "Label 12 34 56". Empty cells drop out.
pdf_pages <- function(path) {
  pdftools::pdf_text(path) %>%
    map_chr(function(page) {
      str_split_1(page, "\n") %>%
        str_replace_all("[ \t\u00a0]+", " ") %>%
        trim() %>%
        discard(~ .x == "") %>%
        str_c(collapse = "\n")
    })
}

# a string quoted for notes text: 'text', or "text" if it holds a single quote
quote_text <- function(s) {
  s <- s %>%
    str_replace_all(fixed("\\"), "\\\\") %>%
    str_replace_all(fixed("\t"), "\\t") %>%
    str_replace_all(fixed("\r"), "\\r") %>%
    str_replace_all(fixed("\n"), "\\n")
  if (str_detect(s, fixed("'")) && !str_detect(s, fixed("\""))) return(str_c("\"", s, "\""))
  str_c("'", str_replace_all(s, fixed("'"), "\\'"), "'")
}
quote_list <- function(x) str_c("[", str_c(map_chr(x, quote_text), collapse = ", "), "]")

# first match of a regex: c(match, groups...) with "" for groups that didn't take part, or NULL
re_search <- function(rx, text) {
  m <- str_match(text, rx)
  if (is.na(m[1, 1])) NULL else replace_na(m[1, ], "")
}

# split squashed header text ('LibDemReformUKGreen') into known keys, longest match first at each
# position; unknown characters are skipped, or with strict the whole match fails (NULL)
greedy_keys <- function(sq, keys, strict = FALSE) {
  out <- character(0); i <- 1
  while (i <= str_length(sq)) {
    k <- keys[str_starts(str_sub(sq, i), fixed(keys))][1]
    if (is.na(k)) { if (strict) return(NULL); i <- i + 1; next }
    out <- c(out, k); i <- i + str_length(k)
  }
  out
}

# drop heading phrases (runs of consecutive words equal to one of `phrases`, each a character vector of
# words, longest first) from one line's words
drop_phrases <- function(words, phrases) {
  words <- arrange(words, x); kept <- rep(TRUE, nrow(words)); i <- 1
  while (i <= nrow(words)) {
    hit <- detect(phrases, ~ i + length(.x) - 1 <= nrow(words) && all(words$text[i:(i + length(.x) - 1)] == .x))
    if (!is.null(hit)) { kept[i:(i + length(hit) - 1)] <- FALSE; i <- i + length(hit) } else i <- i + 1
  }
  words[kept, ]
}

# Words of each page (pdftools::pdf_data) grouped into lines by position. A row whose label is
# wrapped onto lines above and below its numbers (so the numbers sit on a line of their own) gets
# its label back: text-only lines just above/below and wholly left of the numbers are joined to it.
# Returns per page list(words = tibble with a 'line' column, lines = tibble(id, y, text)).
NUMWORD <- "^\\d[\\d,]*(\\.\\d+)?%?$"
pdf_layout <- function(path, tol = 0.5, wrap_gap = 0.9) {   # both in units of the font height
  map(pdftools::pdf_data(path), function(w) {
    if (!nrow(w)) return(list(words = mutate(w, line = integer(0)), lines = tibble(id = integer(0), y = numeric(0), text = character(0))))
    w <- arrange(w, y, x)
    # a new line starts wherever a word sits more than tol font-heights below the current line's first word
    w$line <- accumulate(seq_len(nrow(w))[-1], function(st, i) {
      if (w$y[i] - st[2] > tol * max(w$height[i], 1)) c(st[1] + 1, w$y[i]) else st
    }, .init = c(1, w$y[1])) %>%
      map_int(1)
    w <- w %>%
      arrange(line, x) %>%
      mutate(num = str_detect(text, NUMWORD))
    ln <- w %>%
      summarise(y = min(y), isnum = all(num), anynum = any(num), xmin = min(x), xmax = max(x + width),
                lh = max(height), .by = line)
    # a numbers-only line takes over a text-only neighbour just above or below that ends left of it
    owner <- ln$line
    for (k in which(ln$isnum)) {
      for (j in c(k - 1, k + 1)) {
        if (j < 1 || j > nrow(ln) || owner[j] != ln$line[j] || ln$anynum[j]) next
        if (ln$xmax[j] < ln$xmin[k] && abs(ln$y[k] - ln$y[j]) <= wrap_gap * ln$lh[k]) owner[j] <- ln$line[k]
      }
    }
    # merged lines: label words (from above, then below) before the line's own words
    w <- w %>%
      mutate(from = line, line = owner[match(line, ln$line)], moved = from != line) %>%
      arrange(line, !moved, if_else(moved, from, 0L), x) %>%
      select(-moved)
    lines <- w %>%
      summarise(text = str_c(text, collapse = " "), .by = line) %>%
      left_join(select(ln, line, y), by = "line") %>%
      select(id = line, y, text)
    list(words = w, lines = lines)
  })
}
