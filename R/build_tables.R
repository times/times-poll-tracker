# Combine per-poll JSON (data/extracted/) into flat tables.
#
# Committed (outputs/): polls.csv, headlines.csv (long), headlines_wide.csv, questions.csv, options.csv,
# and outputs/crosstabs/<pollster>_<year>.csv, the full crosstabs (long format).
#
#     Rscript R/build_tables.R

source("R/common.R")
source("R/scrape.R")

PARTIES <- c("LAB", "CON", "REF", "LD", "GRN", "SNP", "PC", "RB", "YP", "OTH")
WIDE_FIELDS <- c("poll_id", "pollster_id", "fieldwork_start", "fieldwork_end", "published_date",
                 "geography_vi_base", "sample_size_total", "headline_method", "client")

report <- function(n, path) cat(sprintf("wrote %6d rows  outputs/%s\n", n, basename(path)))

# headlines_wide rows from polls (records), headline records and the poll ids that name Restore Britain
wide_rows <- function(polls, heads, rb_ids, round2) {
  by <- list(); by_gb <- list()
  for (h in heads) if (!is.null(h$pct_gb) && !(length(h$pct_gb) == 1 && is.na(h$pct_gb)) && round2$has_gb(h)) by_gb[[h$poll_id]][[h$party_code]] <- round2$gb(h)
  for (h in heads) by[[h$poll_id]][[h$party_code]] <- round2$pct(h)
  lapply(polls, function(p) {
    row <- lapply(setNames(WIDE_FIELDS, WIDE_FIELDS), function(k) p[[k]])
    b <- by[[p$poll_id]]
    for (k in PARTIES) row <- pyset(row, k, if (is.null(b)) NULL else b[[k]])
    g <- by_gb[[p$poll_id]]
    if (length(g)) for (k in PARTIES) row <- pyset(row, paste0(k, "_gb"), g[[k]])
    row$rb_named <- p$poll_id %in% rb_ids
    row
  })
}
# round(x, 2), keeping Python's int/float distinction (round of an int stays an int)
round2_value <- function(x) if (is.integer(x)) x else pyround(x, 2)

main <- function() {
  files <- list.files(EXTRACTED, "\\.json$", recursive = TRUE)
  files <- files[order(dirname(files), basename(files), method = "radix")]
  polls <- list(); heads <- list(); qs <- list(); opts <- list(); res <- list()
  for (f in files) {
    d <- read_json_file(file.path(EXTRACTED, f))
    d$poll$extracted_json <- file.path("data", "extracted", f)
    polls[[length(polls) + 1]] <- d$poll
    heads <- c(heads, d$headline); qs <- c(qs, d$questions); opts <- c(opts, d$options); res <- c(res, d$results)
  }
  key1 <- vapply(polls, function(p) if (is.null(p$fieldwork_end)) "" else p$fieldwork_end, "")
  key2 <- vapply(polls, function(p) p$pollster_id, "")
  polls <- polls[order(key1, key2, method = "radix")]
  write_records(polls, outp("polls.csv")); report(length(polls), outp("polls.csv"))
  write_records(heads, outp("headlines.csv")); report(length(heads), outp("headlines.csv"))
  rb <- unique(vapply(Filter(function(o) identical(o$party_code, "RB"), opts), function(o) o$poll_id, ""))
  wide <- wide_rows(polls, heads, rb, list(has_gb = function(h) TRUE, gb = function(h) round2_value(h$pct_gb),
                                           pct = function(h) round2_value(h$pct_from_tables)))
  write_records(wide, outp("headlines_wide.csv")); report(length(wide), outp("headlines_wide.csv"))
  write_records(qs, outp("questions.csv")); report(length(qs), outp("questions.csv"))
  write_records(opts, outp("options.csv")); report(length(opts), outp("options.csv"))
  unlink(list.files(CROSSTABS, "\\.csv$", full.names = TRUE))
  n <- write_crosstabs(res)
  cat(sprintf("wrote %6d rows  outputs/crosstabs/ (%d files, one per pollster per year)\n", length(res), n))
}

if (sys.nframe() == 0) main()
