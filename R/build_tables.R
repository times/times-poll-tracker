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

# round to 2 places, but whole numbers stored as integers stay integers (they print as "35", not "35.0")
round2_value <- function(x) if (is.integer(x)) x else round_to(x, 2)

# poll_id -> party -> value, from the headline records (a later record for the same party wins)
by_poll <- function(heads, value) {
  heads %>%
    split(map_chr(heads, "poll_id")) %>%
    map(~ reduce(.x, function(acc, h) set_field(acc, h$party_code, value(h)), .init = list()))
}

# one headlines_wide row per poll: the poll fields, each party's share, the GB-base shares if the poll
# has any, and whether the poll names Restore Britain
wide_rows <- function(polls, heads, rb_ids) {
  pct <- by_poll(heads, function(h) round2_value(h$pct_from_tables))
  gb <- heads %>%
    keep(~ !is.null(.x$pct_gb) && !(length(.x$pct_gb) == 1 && is.na(.x$pct_gb))) %>%
    by_poll(function(h) round2_value(h$pct_gb))
  map(polls, function(p) {
    row <- map(set_names(WIDE_FIELDS), ~ p[[.x]]) %>%
      list_modify(!!!map(set_names(PARTIES), ~ pct[[p$poll_id]][[.x]]))
    g <- gb[[p$poll_id]]
    if (length(g)) row <- list_modify(row, !!!map(set_names(str_c(PARTIES, "_gb")), ~ g[[str_remove(.x, "_gb$")]]))
    list_modify(row, rb_named = p$poll_id %in% rb_ids)
  })
}

write_table <- function(records, name) {
  write_records(records, outp(name))
  cat(sprintf("wrote %6d rows  outputs/%s\n", length(records), name))
}

main <- function() {
  extracted <- tibble(file = list.files(EXTRACTED, "\\.json$", recursive = TRUE)) %>%
    arrange(dirname(file), basename(file)) %>%
    pull(file) %>%
    map(function(f) {
      d <- read_json_file(file.path(EXTRACTED, f))
      d$poll$extracted_json <- file.path("data", "extracted", f)
      d
    })
  polls <- tibble(poll = map(extracted, "poll")) %>%
    mutate(end = map_chr(poll, ~ .x$fieldwork_end %||% ""),
           pollster = map_chr(poll, "pollster_id")) %>%
    arrange(end, pollster) %>%
    pull(poll)
  heads <- list_c(map(extracted, "headline"))
  opts <- list_c(map(extracted, "options"))
  results <- list_c(map(extracted, "results"))
  rb <- opts %>%
    keep(~ identical(.x$party_code, "RB")) %>%
    map_chr("poll_id") %>%
    unique()

  write_table(polls, "polls.csv")
  write_table(heads, "headlines.csv")
  write_table(wide_rows(polls, heads, rb), "headlines_wide.csv")
  write_table(list_c(map(extracted, "questions")), "questions.csv")
  write_table(opts, "options.csv")
  unlink(list.files(CROSSTABS, "\\.csv$", full.names = TRUE))
  n <- write_crosstabs(results)
  cat(sprintf("wrote %6d rows  outputs/crosstabs/ (%d files, one per pollster per year)\n", length(results), n))
}

if (sys.nframe() == 0) main()
