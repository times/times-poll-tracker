# Shared helpers for the Times poll tracker.
#
# Every script starts with source("R/common.R") and is run from the repository root, e.g.
#   Rscript R/average.R
# Set TRACKER_OUTPUTS to read and write another outputs folder (used to test changes without touching outputs/).
#
# The writers below produce files in the same format the tracker has always used (CSV with \r\n line ends,
# numbers written the shortest way that reads back exactly, 31.0 rather than 31 for decimals, True/False),
# so a rebuild with no new polls leaves the files byte-for-byte unchanged.

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})
options(warn = 1, scipen = 999)
Sys.setlocale("LC_COLLATE", "C")
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))   # Rscript can start in the C locale, which garbles '±' and '£'

REPO <- normalizePath(Sys.getenv("TRACKER_REPO", "."), mustWork = TRUE)
OUTPUTS <- Sys.getenv("TRACKER_OUTPUTS", file.path(REPO, "outputs"))
outp <- function(...) file.path(OUTPUTS, ...)

MAIN <- c("LAB", "CON", "REF", "LD", "GRN")                     # the five parties the average tracks
ALL_PARTIES <- c("LAB", "CON", "REF", "LD", "GRN", "SNP", "PC", "RB", "YP", "OTH")
START <- as.Date("2024-07-05")                                   # day after the 2024 general election

# widget colours: code, name, line colour, text colour
WIDGET_PARTIES <- data.frame(
  code = c("LAB", "CON", "REF", "LD", "GRN"),
  name = c("Labour", "Conservative", "Reform UK", "Lib Dem", "Green"),
  colour = c("#da5c5b", "#4093b2", "#12b6cf", "#d8ad45", "#72a768"),
  text_colour = c("#c5494a", "#4093b2", "#12b6cf", "#957224", "#4f8247"),
  stringsAsFactors = FALSE)
NAMES <- c(yougov = "YouGov", moreincommon = "More in Common", findoutnow = "Find Out Now", opinium = "Opinium",
           survation = "Survation", bmg = "BMG", freshwater = "Freshwater Strategy", trajectory = "Trajectory",
           ipsos = "Ipsos", deltapoll = "Deltapoll")
firm_name <- function(f) ifelse(f %in% names(NAMES), NAMES[f], f)
widget_parties_json <- function() {
  lapply(seq_len(nrow(WIDGET_PARTIES)), function(i) as.list(WIDGET_PARTIES[i, ]))
}

# ---------------------------------------------------------------- reading

# every column as text, empty cells kept as "" (never NA), like Python's csv module
# a CSV as all-character columns, exactly as Python's csv module reads it ("" stays "", spaces kept,
# doubled quotes inside quoted multi-line fields unescaped once)
read_chr <- function(f) {
  read.csv(f, colClasses = "character", na.strings = character(0), strip.white = FALSE, check.names = FALSE,
           encoding = "UTF-8", quote = "\"", comment.char = "")
}
num <- function(x) suppressWarnings(as.numeric(x))
truthy <- function(x) !is.na(x) & x != 0            # Python truthiness for a number (None and 0 are false)
or0 <- function(x) ifelse(truthy(x), x, 0)          # Python `x or 0`

# ---------------------------------------------------------------- numbers

# Python's round(x, d): round half to even on the exact binary value, as C's printf does
pyround <- function(x, d = 0) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x)
  out[ok] <- as.numeric(sprintf(paste0("%.", d, "f"), x[ok]))
  names(out) <- names(x)
  out
}

# numpy's pairwise sum (np.sum / np.mean on a float array), so starting values match exactly
np_sum <- function(a) {
  n <- length(a)
  if (n < 8) { s <- 0; for (v in a) s <- s + v; return(s) }
  if (n <= 128) {
    r <- a[1:8]
    i <- 9
    while (i <= n - (n %% 8)) { r <- r + a[i:(i + 7)]; i <- i + 8 }
    s <- ((r[1] + r[2]) + (r[3] + r[4])) + ((r[5] + r[6]) + (r[7] + r[8]))
    while (i <= n) { s <- s + a[i]; i <- i + 1 }
    return(s)
  }
  n2 <- n %/% 2
  n2 <- n2 - n2 %% 8
  np_sum(a[1:n2]) + np_sum(a[(n2 + 1):n])
}

# a float written as Python writes it (repr): shortest digits that read back exactly, '31.0' not '31'
# text -> double, correctly rounded as Python's float() (R's own parser can be a bit out on 17 digits)
parse_num_text <- function(v) {               # correctly rounded, as Python's float()
  if (!length(v)) return(numeric(0))
  out <- tryCatch(as.numeric(jsonlite::parse_json(paste0("[", paste(v, collapse = ","), "]"), simplifyVector = TRUE)),
                  error = function(e) NULL)
  if (is.null(out) || length(out) != length(v))
    out <- vapply(v, function(x) tryCatch(jsonlite::parse_json(x), error = function(e) as.numeric(x)), 0, USE.NAMES = FALSE)
  out
}

pyfloat <- function(x) {
  out <- rep("", length(x))
  out[is.nan(x)] <- "nan"
  out[!is.na(x) & is.infinite(x)] <- ifelse(x[!is.na(x) & is.infinite(x)] > 0, "inf", "-inf")
  idx <- which(is.finite(x))
  if (!length(idx)) return(out)
  v <- x[idx]
  # shortest digits that round-trip: %.15g is exact when 15 or fewer digits suffice; else 16, else 17
  m <- character(length(v)); todo <- seq_along(v)
  for (k in 15:17) {
    s <- sprintf(paste0("%.", k - 1, "e"), v[todo])
    hit <- if (k == 17) rep(TRUE, length(todo)) else parse_num_text(s) == v[todo]
    m[todo[hit]] <- s[hit]
    todo <- todo[!hit]
    if (!length(todo)) break
  }
  neg <- startsWith(m, "-")
  mant <- sub("^-", "", sub("e.*$", "", m)); ex <- as.integer(sub("^.*e", "", m))
  digits <- sub("0+$", "", sub(".", "", mant, fixed = TRUE))
  digits[digits == ""] <- "0"
  zero <- v == 0
  ex[zero] <- 0L; digits[zero] <- "0"
  nd <- nchar(digits)
  res <- character(length(v))
  fixed <- ex >= -4 & ex < 16
  # fixed notation
  f <- which(fixed)
  if (length(f)) {
    d <- digits[f]; e <- ex[f]; n <- nd[f]
    r <- ifelse(e < 0, paste0("0.", strrep("0", pmax(0, -e - 1)), d),
         ifelse(n <= e + 1, paste0(d, strrep("0", pmax(0, e + 1 - n)), ".0"),
                paste0(substr(d, 1, e + 1), ".", substr(d, e + 2, n))))
    res[f] <- r
  }
  g <- which(!fixed)
  if (length(g)) {
    d <- digits[g]; e <- ex[g]
    mm <- ifelse(nchar(d) > 1, paste0(substr(d, 1, 1), ".", substr(d, 2, nchar(d))), d)
    res[g] <- paste0(mm, "e", ifelse(e < 0, "-", "+"), sprintf("%02d", abs(e)))
  }
  res[neg] <- paste0("-", res[neg])
  out[idx] <- res
  out
}

# ---------------------------------------------------------------- dates and sorting

iso <- function(d) format(d, "%Y-%m-%d")
now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M+00:00", tz = "UTC")
# rank strings in byte order (as Python sorts them), for multi-key and descending sorts
crank <- function(x) match(x, sort(unique(x), method = "radix"))
# every 7th day back from the last, oldest first (the widgets' weekly points)
weekly <- function(days) rev(rev(days)[seq(1, length(days), by = 7)])

# ---------------------------------------------------------------- writing

csv_field <- function(col) {
  if (is.logical(col)) return(ifelse(is.na(col), "", ifelse(col, "True", "False")))
  if (is.integer(col)) return(ifelse(is.na(col), "", as.character(col)))
  if (is.double(col)) return(pyfloat(col))
  col <- as.character(col)
  col[is.na(col)] <- ""
  col
}
csv_quote <- function(s) {
  need <- grepl("[,\"\r\n]", s)
  s[need] <- paste0("\"", gsub("\"", "\"\"", s[need], fixed = TRUE), "\"")
  s
}
write_text <- function(text, f) {
  con <- file(f, "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
}
# a data frame as Python's csv.DictWriter writes it (QUOTE_MINIMAL, \r\n line ends by default)
write_pycsv <- function(df, f, eol = "\r\n") {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  lines <- csv_quote(names(df))
  header <- paste(lines, collapse = ",")
  body <- if (nrow(df)) do.call(paste, c(lapply(df, function(c) csv_quote(csv_field(c))), sep = ",")) else character(0)
  write_text(paste0(c(header, body), eol, collapse = ""), f)
}

# JSON as Python's json.dumps writes it. R values: a named list is an object (keys in order), an unnamed list
# is an array, a length-1 vector is a scalar (NULL or NA is null). Use as.list() for a vector that must be
# an array. Integers stay integers; doubles are written as Python floats (29.0).
json_str <- function(s, ascii) {
  s <- enc2utf8(s)
  if (!grepl("[\"\\\\\001-\037]", s, perl = TRUE) && (!ascii || !grepl("[^\001-\177]", s, perl = TRUE)))
    return(paste0("\"", s, "\""))                   # nothing to escape
  cps <- utf8ToInt(s)
  out <- character(length(cps))
  for (i in seq_along(cps)) {
    c <- cps[i]
    out[i] <- if (c == 34) "\\\"" else if (c == 92) "\\\\" else if (c == 10) "\\n" else if (c == 13) "\\r" else
      if (c == 9) "\\t" else if (c == 8) "\\b" else if (c == 12) "\\f" else if (c < 32) sprintf("\\u%04x", c) else
      if (ascii && c > 126) {
        if (c > 0xFFFF) { c <- c - 0x10000; sprintf("\\u%04x\\u%04x", 0xD800 + c %/% 1024, 0xDC00 + c %% 1024) }
        else sprintf("\\u%04x", c)
      } else intToUtf8(c)
  }
  paste0("\"", paste(out, collapse = ""), "\"")
}
# compact output uses "," and ":" unless py_default = TRUE (Python's json.dumps default ", " and ": ")
to_pyjson <- function(x, indent = NULL, ascii = FALSE, level = 0, py_default = FALSE) {
  nl <- function(l) if (is.null(indent)) "" else paste0("\n", strrep(" ", indent * l))
  sep <- if (is.null(indent) && py_default) ", " else ","
  kv <- if (is.null(indent) && !py_default) ":" else ": "
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (!length(x)) return(if (!is.null(names(x))) "{}" else "[]")
    inner <- vapply(x, to_pyjson, "", indent = indent, ascii = ascii, level = level + 1, py_default = py_default)
    if (!is.null(names(x))) {
      inner <- paste0(vapply(names(x), json_str, "", ascii = ascii), kv, inner)
      return(paste0("{", nl(level + 1), paste(inner, collapse = paste0(sep, nl(level + 1))), nl(level), "}"))
    }
    return(paste0("[", nl(level + 1), paste(inner, collapse = paste0(sep, nl(level + 1))), nl(level), "]"))
  }
  if (length(x) != 1) stop("to_pyjson: use as.list() for arrays (got a vector of length ", length(x), ")")
  if (is.double(x) && is.nan(x)) return("NaN")
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (x) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.double(x)) return(pyfloat(x))
  json_str(as.character(x), ascii)
}
write_json_py <- function(x, f, indent = NULL, ascii = FALSE) write_text(to_pyjson(x, indent, ascii), f)
read_json_file <- function(f) fromJSON(f, simplifyVector = FALSE)
