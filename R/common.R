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
read_chr <- function(f) {
  d <- fread(f, colClasses = "character", na.strings = NULL, encoding = "UTF-8", showProgress = FALSE)
  setDF(d)
  d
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
pyfloat <- function(x) {
  out <- rep("", length(x))
  out[is.nan(x)] <- "nan"
  idx <- which(!is.na(x))
  if (!length(idx)) return(out)
  v <- x[idx]
  res <- character(length(v))
  ax <- abs(v)
  fixed <- ax == 0 | (ax >= 1e-4 & ax < 1e16)
  todo <- which(fixed)
  for (k in 0:17) {
    if (!length(todo)) break
    s <- sprintf(paste0("%.", k, "f"), v[todo])
    hit <- as.numeric(s) == v[todo]
    res[todo[hit]] <- if (k == 0) paste0(s[hit], ".0") else s[hit]
    todo <- todo[!hit]
  }
  for (j in which(!fixed)) {
    for (k in 0:16) {
      s <- sprintf(paste0("%.", k, "e"), v[j])
      if (as.numeric(s) == v[j]) break
    }
    res[j] <- sub("e([+-])0*(\\d\\d)", "e\\1\\2", s)
  }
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
to_pyjson <- function(x, indent = NULL, ascii = FALSE, level = 0) {
  nl <- function(l) if (is.null(indent)) "" else paste0("\n", strrep(" ", indent * l))
  sep <- if (is.null(indent)) "," else ","
  kv <- if (is.null(indent)) ":" else ": "
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (!length(x)) return(if (!is.null(names(x))) "{}" else "[]")
    inner <- vapply(x, to_pyjson, "", indent = indent, ascii = ascii, level = level + 1)
    if (!is.null(names(x))) {
      inner <- paste0(vapply(names(x), json_str, "", ascii = ascii), kv, inner)
      return(paste0("{", nl(level + 1), paste(inner, collapse = paste0(sep, nl(level + 1))), nl(level), "}"))
    }
    return(paste0("[", nl(level + 1), paste(inner, collapse = paste0(sep, nl(level + 1))), nl(level), "]"))
  }
  if (length(x) != 1) stop("to_pyjson: use as.list() for arrays (got a vector of length ", length(x), ")")
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (x) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.double(x)) return(pyfloat(x))
  json_str(as.character(x), ascii)
}
write_json_py <- function(x, f, indent = NULL, ascii = FALSE) write_text(to_pyjson(x, indent, ascii), f)
read_json_file <- function(f) fromJSON(f, simplifyVector = FALSE)
