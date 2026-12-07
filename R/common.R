# Shared helpers for the Times poll tracker.
#
# Every script starts with source("R/common.R") and is run from the repository root, e.g.
#   Rscript R/average.R
# Set TRACKER_OUTPUTS to read and write another outputs folder (used to test changes without touching outputs/).
#
# The tracker's files have a fixed format, so a rebuild with no new polls leaves them byte-for-byte unchanged:
# CSV with \r\n line ends and minimal quoting, True/False for logicals, and numbers written the shortest way that
# reads back exactly, with decimals always showing a point (31.0, not 31). save_csv() and save_json() write it.

suppressPackageStartupMessages(library(tidyverse))
options(warn = 1, scipen = 999, dplyr.summarise.inform = FALSE)
Sys.setlocale("LC_COLLATE", "C")
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))   # Rscript can start in the C locale, which garbles '±' and '£'

REPO <- normalizePath(Sys.getenv("TRACKER_REPO", "."), mustWork = TRUE)
OUTPUTS <- Sys.getenv("TRACKER_OUTPUTS", file.path(REPO, "outputs"))
outp <- function(...) file.path(OUTPUTS, ...)

MAIN <- c("LAB", "CON", "REF", "LD", "GRN")                     # the five parties the average tracks
ALL_PARTIES <- c("LAB", "CON", "REF", "LD", "GRN", "SNP", "PC", "RB", "YP", "OTH")
START <- as.Date("2024-07-05")                                   # day after the 2024 general election

# widget colours: code, name, line colour, text colour
WIDGET_PARTIES <- tibble(
  code = c("LAB", "CON", "REF", "LD", "GRN"),
  name = c("Labour", "Conservative", "Reform UK", "Lib Dem", "Green"),
  colour = c("#da5c5b", "#4093b2", "#12b6cf", "#d8ad45", "#72a768"),
  text_colour = c("#c5494a", "#4093b2", "#12b6cf", "#957224", "#4f8247"))
NAMES <- c(yougov = "YouGov", moreincommon = "More in Common", findoutnow = "Find Out Now", opinium = "Opinium",
           survation = "Survation", bmg = "BMG", freshwater = "Freshwater Strategy", trajectory = "Trajectory",
           ipsos = "Ipsos", deltapoll = "Deltapoll")
firm_name <- function(f) coalesce(unname(NAMES[f]), f)
widget_parties_json <- function() transpose(as.list(WIDGET_PARTIES))

# ---------------------------------------------------------------- reading

# a CSV with every column as text: empty cells stay "" (never NA), spaces are kept
read_chr <- function(f) {
  read_csv(f, col_types = cols(.default = col_character()), na = character(), trim_ws = FALSE, progress = FALSE)
}
read_json_file <- function(f) jsonlite::fromJSON(f, simplifyVector = FALSE)
num <- function(x) suppressWarnings(as.numeric(x))
nonzero <- function(x) !is.na(x) & x != 0              # a count we can use: known and not zero

# text -> double, correctly rounded (R's own parser can be one bit out on 17-digit decimals)
parse_num_text <- function(v) {
  if (!length(v)) return(numeric(0))
  out <- tryCatch(as.numeric(jsonlite::parse_json(str_c("[", str_c(v, collapse = ","), "]"), simplifyVector = TRUE)),
                  error = function(e) NULL)
  if (is.null(out) || length(out) != length(v))
    out <- map_dbl(v, function(x) tryCatch(jsonlite::parse_json(x), error = function(e) as.numeric(x)))
  unname(out)
}

# ---------------------------------------------------------------- numbers

# round half to even on the exact binary value (so 0.125 -> 0.12 but 0.15 -> 0.1, as printf does)
round_to <- function(x, d = 0) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x)
  out[ok] <- as.numeric(sprintf(str_c("%.", d, "f"), x[ok]))
  names(out) <- names(x)
  out
}

# pairwise summation (blocks of 8, split in halves above 128): the average's starting value is a mean computed
# this way, and changing the order of the additions would move the published history in the last decimal
pairwise_sum <- function(a) {
  n <- length(a)
  if (n < 8) return(Reduce(`+`, a, 0))
  if (n > 128) {
    h <- n %/% 2
    h <- h - h %% 8
    return(pairwise_sum(a[1:h]) + pairwise_sum(a[(h + 1):n]))
  }
  blocks <- n %/% 8
  r <- Reduce(`+`, split(a[seq_len(blocks * 8)], rep(seq_len(blocks), each = 8)))
  s <- ((r[1] + r[2]) + (r[3] + r[4])) + ((r[5] + r[6]) + (r[7] + r[8]))
  Reduce(`+`, a[-seq_len(blocks * 8)], s)
}

# numbers as text: the shortest digits that read back exactly; decimals keep a point ('31.0'), big and tiny
# values use an exponent ('1e-05'); NaN and infinities as 'nan', 'inf', '-inf'
num_str <- function(x) {
  # fast path for one ordinary number (the JSON writer calls this per value): %.15g / %.16g / %.17g give the
  # same digits as the general method below, which handles vectors, exponents and inf / nan
  if (length(x) == 1 && is.finite(x) && (x == 0 || (abs(x) >= 1e-4 && abs(x) < 1e15))) {
    for (k in 15:17) {
      s <- sprintf("%.*g", k, x)
      if (k == 17L || parse_num_text(s) == x) break   # not as.numeric: R's own reader misrounds 16+ digits
    }
    return(if (str_detect(s, "[.e]")) s else str_c(s, ".0"))
  }
  out <- rep("", length(x))
  out[is.nan(x)] <- "nan"
  inf <- !is.na(x) & is.infinite(x)
  out[inf] <- if_else(x[inf] > 0, "inf", "-inf")
  idx <- which(is.finite(x))
  if (!length(idx)) return(out)
  v <- x[idx]
  # mantissa with 15 significant digits if that reads back exactly, else 16, else 17
  m <- character(length(v)); todo <- seq_along(v)
  for (k in 15:17) {
    s <- sprintf(str_c("%.", k - 1, "e"), v[todo])
    hit <- if (k == 17) rep(TRUE, length(todo)) else parse_num_text(s) == v[todo]
    m[todo[hit]] <- s[hit]
    todo <- todo[!hit]
    if (!length(todo)) break
  }
  neg <- str_starts(m, "-")
  ex <- as.integer(str_remove(m, "^.*e"))
  digits <- m %>% str_remove("e.*$") %>% str_remove("^-") %>% str_remove(fixed(".")) %>% str_remove("0+$")
  digits[digits == ""] <- "0"
  ex[v == 0] <- 0L; digits[v == 0] <- "0"
  nd <- str_length(digits)
  fixed_pt <- ex >= -4 & ex < 16
  res <- case_when(
    fixed_pt & ex < 0 ~ str_c("0.", strrep("0", pmax(0, -ex - 1)), digits),
    fixed_pt & nd <= ex + 1 ~ str_c(digits, strrep("0", pmax(0, ex + 1 - nd)), ".0"),
    fixed_pt ~ str_c(str_sub(digits, 1, ex + 1), ".", str_sub(digits, ex + 2, nd)),
    TRUE ~ str_c(if_else(nd > 1, str_c(str_sub(digits, 1, 1), ".", str_sub(digits, 2)), digits),
                 "e", if_else(ex < 0, "-", "+"), sprintf("%02d", abs(ex))))
  res[neg] <- str_c("-", res[neg])
  out[idx] <- res
  out
}

# ---------------------------------------------------------------- dates and sorting

iso <- function(d) format(d, "%Y-%m-%d")
now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M+00:00", tz = "UTC")
# rank of each string in byte order, for multi-key and descending sorts
byte_rank <- function(x) match(x, sort(unique(x), method = "radix"))
# every 7th day back from the last, oldest first (the widgets' weekly points)
weekly <- function(days) rev(rev(days)[seq(1, length(days), by = 7)])

# ---------------------------------------------------------------- writing

write_text <- function(text, f) {
  con <- file(f, "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
}

csv_field <- function(col) {
  if (is.logical(col)) return(if_else(col, "True", "False", missing = ""))
  if (is.integer(col)) return(if_else(is.na(col), "", as.character(col)))
  if (is.double(col)) return(num_str(col))
  coalesce(as.character(col), "")
}
csv_quote <- function(s) {
  need <- str_detect(s, "[,\"\r\n]")
  s[need] <- str_c("\"", str_replace_all(s[need], fixed("\""), "\"\""), "\"")
  s
}
# a data frame as CSV in the tracker's format (minimal quoting, \r\n line ends by default)
save_csv <- function(df, f, eol = "\r\n") {
  df <- as.data.frame(df)
  header <- str_c(csv_quote(names(df)), collapse = ",")
  body <- if (nrow(df)) exec(paste, !!!unname(map(df, function(col) csv_quote(csv_field(col)))), sep = ",") else character(0)
  write_text(str_c(c(header, body), eol, collapse = ""), f)
}

# JSON in the tracker's format. R values: a named list is an object (keys in order), an unnamed list is an array,
# a length-1 vector is a scalar (NULL or NA is null). Use as.list() for a vector that must be an array. Integers
# are written as integers and doubles always with a point (29.0). With ascii = TRUE everything outside printable
# ASCII is written as a \u escape.
# paste0 rather than str_c in the two functions below: they run once per value written, and str_c's
# argument checks would make writing the extracted JSON several times slower
json_escape <- function(s, ascii) {
  s <- enc2utf8(s)
  plain <- !str_detect(s, "[\"\\\\\\x00-\\x1f]") && !(ascii && str_detect(s, "[^\\x01-\\x7f]"))
  if (plain) return(paste0("\"", s, "\""))
  s <- s %>%
    str_replace_all(fixed("\\"), "\\\\") %>% str_replace_all(fixed("\""), "\\\"") %>%
    str_replace_all(fixed("\n"), "\\n") %>% str_replace_all(fixed("\r"), "\\r") %>% str_replace_all(fixed("\t"), "\\t") %>%
    str_replace_all(fixed("\b"), "\\b") %>% str_replace_all(fixed("\f"), "\\f") %>%
    str_replace_all("[\\x01-\\x1f]", function(m) sprintf("\\u%04x", map_int(m, utf8ToInt)))
  if (ascii) s <- str_replace_all(s, "[^\\x00-\\x7e]", function(m) map_chr(m, function(ch) {
    c <- utf8ToInt(ch)
    if (c <= 0xFFFF) return(sprintf("\\u%04x", c))
    c <- c - 0x10000                                 # outside the basic plane: a surrogate pair
    sprintf("\\u%04x\\u%04x", 0xD800 + c %/% 1024, 0xDC00 + c %% 1024)
  }))
  paste0("\"", s, "\"")
}
# compact output uses "," and ":" (or ", " and ": " with spaced = TRUE); indent gives one item per line
json_text <- function(x, indent = NULL, ascii = FALSE, level = 0, spaced = FALSE) {
  nl <- function(l) if (is.null(indent)) "" else paste0("\n", strrep(" ", indent * l))
  sep <- if (is.null(indent) && spaced) ", " else ","
  kv <- if (is.null(indent) && !spaced) ":" else ": "
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (!length(x)) return(if (!is.null(names(x))) "{}" else "[]")
    inner <- unname(map_chr(x, json_text, indent = indent, ascii = ascii, level = level + 1, spaced = spaced))
    brackets <- c("[", "]")
    if (!is.null(names(x))) {
      inner <- paste0(map_chr(names(x), json_escape, ascii = ascii), kv, inner)
      brackets <- c("{", "}")
    }
    return(paste0(brackets[1], nl(level + 1), paste0(inner, collapse = paste0(sep, nl(level + 1))), nl(level), brackets[2]))
  }
  if (length(x) != 1) stop("json_text: use as.list() for arrays (got a vector of length ", length(x), ")")
  if (is.double(x) && is.nan(x)) return("NaN")
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (x) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.double(x)) return(num_str(x))
  json_escape(as.character(x), ascii)
}
save_json <- function(x, f, indent = NULL, ascii = FALSE) write_text(json_text(x, indent, ascii), f)
