# Shared plumbing for the poll scrapers: polite HTTP, raw-file archive, date parsing, party and
# crossbreak codes. Port of tracker/common.py; sourced after R/common.R.

suppressPackageStartupMessages({ library(httr2) })

DATA <- file.path(REPO, "data")                   # local only (gitignored): raw downloads, per-poll JSON
RAW <- file.path(DATA, "raw")
EXTRACTED <- file.path(DATA, "extracted")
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
  m[!duplicated(m$url, fromLast = TRUE), ]          # dict by url: the last row wins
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
  if (s > e) s <- as.Date(sprintf("%04d-%02d-%02d", yr[1] - 1, mon[1], day[1]))   # '30 December - 2 January 2027'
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
