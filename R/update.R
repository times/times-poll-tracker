# Check every pollster for new polls and add them to the master files, without re-downloading or
# re-parsing anything already known.
#
#     Rscript R/update.R                  # all firms
#     Rscript R/update.R opinium yougov   # some firms
#     Rscript R/update.R --dry-run        # list new files, download nothing
#     Rscript R/update.R --lookback 90    # look further back than the default 45 days
#     Rscript R/update.R --seed           # rebuild registry/files_seen.csv from the local archive
#
# How it stays cheap:
# - Master files (committed): outputs/polls.csv, headlines.csv, headlines_wide.csv, questions.csv,
#   options.csv. registry/files_seen.csv lists every tables file ever looked at (URL, hash, what
#   happened to it, which poll it became).
# - For each firm, discovery only looks back `lookback` days from that firm's latest poll in polls.csv
#   (catching late uploads and re-uploads), and any URL already in files_seen.csv is skipped before
#   download. Ipsos release pages already checked are listed in registry/pages_seen.txt.
# - New polls are merged into the master CSVs by poll_id (replacing a poll if it was re-parsed), so
#   this works on a fresh clone that has none of the raw files.
# Full rebuild from every archived file is still `Rscript R/run.R --reparse` then `Rscript R/build_tables.R`.

source("R/run.R")
source("R/build_tables.R")

SEEN <- file.path(REPO, "registry", "files_seen.csv")
SEEN_COLS <- c("pollster_id", "url", "source_page_url", "published_at", "sha256", "status", "poll_id", "first_seen", "extra")
DEFAULT_START <- "2024-07-05"

load_seen <- function() {
  if (!file.exists(SEEN)) return(as_tibble(set_names(rep(list(character(0)), length(SEEN_COLS)), SEEN_COLS)))
  latest_per_url(read_chr(SEEN))
}

save_seen <- function(seen) {
  seen %>%
    arrange(pollster_id, published_at, url) %>%
    select(all_of(SEEN_COLS)) %>%
    save_csv(SEEN)
}

# each firm's latest fieldwork end (YouGov's headline-only weeks don't count: their PDFs may still come)
latest_by_firm <- function() {
  if (!file.exists(outp("polls.csv"))) return(list())
  read_chr(outp("polls.csv")) %>%
    filter(extraction_status != "headline_only" | pollster_id != "yougov") %>%
    summarise(latest = max(fieldwork_end), .by = pollster_id) %>%
    with(as.list(set_names(latest, pollster_id)))
}

read_master <- function(name) if (file.exists(outp(name))) read_chr(outp(name)) else tibble()

# merge freshly extracted polls into the master CSVs (replace by poll_id)
merge_polls <- function(new_polls) {
  if (!length(new_polls)) return(invisible())
  ids <- unique(map_chr(new_polls, ~ .x$poll$poll_id))
  tables <- list("polls.csv" = map(new_polls, "poll"),
                 "headlines.csv" = list_c(map(new_polls, "headline")),
                 "questions.csv" = list_c(map(new_polls, "questions")),
                 "options.csv" = list_c(map(new_polls, "options")))
  iwalk(tables, function(add, name) {
    old <- read_master(name)
    if (nrow(old)) old <- filter(old, !poll_id %in% ids)
    rows <- bind_rows(old, records_df(add)) %>%
      mutate(across(everything(), ~ replace_na(.x, "")))
    if (name == "polls.csv") rows <- arrange(rows, fieldwork_end, pollster_id)
    save_csv(rows, outp(name))
  })
  # wide headlines: rebuilt from the merged long table + polls
  heads <- read_master("headlines.csv")
  head_records <- tibble(poll_id = heads$poll_id, party_code = heads$party_code,
                         pct_from_tables = parse_num_text(heads$pct_from_tables),
                         pct_gb = if ("pct_gb" %in% names(heads)) parse_num_text(heads$pct_gb) else NA_real_) %>%
    pmap(list)
  rb <- read_master("options.csv") %>%
    filter(party_code == "RB") %>%
    pull(poll_id) %>%
    unique()
  wide_rows(pmap(read_master("polls.csv"), list), head_records, rb) %>%
    write_records(outp("headlines_wide.csv"))
  # crosstabs: merged into the per-pollster-year files
  write_crosstabs(list_c(map(new_polls, "results")), replace_ids = ids)
}

# YouGov weeks with an article but no results PDF yet: headline (and the spreadsheet's breaks) from
# YouGov's tracker download, stored as headline_only; the PDF replaces it if it appears later
yougov_tracker_weeks <- function(mod, last) {
  meta <- tryCatch(mod$fetch_tracker(), error = function(e) e)
  if (inherits(meta, "error")) {
    log_error("yougov", "tracker", conditionMessage(meta))
    cat(sprintf("  ! yougov tracker download failed: %s\n", conditionMessage(meta)))
    return(list())
  }
  have <- list.files(file.path(EXTRACTED, "yougov"), "\\.json$", full.names = TRUE) %>%
    map_chr(~ read_json_file(.x)$poll$fieldwork_end)
  mod$parse_tracker(file.path(REPO, meta$path), meta, have)$polls %>%
    discard(~ !is.null(last) && .x$poll$fieldwork_end <= last) %>%
    map(function(d) {
      write_extracted(d)
      d$poll$extracted_json <- file.path("data", "extracted", "yougov", str_c(d$poll$poll_id, ".json"))
      cat(sprintf("  + %s  %s  (headline only, from YouGov's tracker download)\n", d$poll$poll_id, top5(d$headline)))
      d
    })
}

# --seed: record every archived file (and the poll it became) so the updater never re-fetches it
seed <- function() {
  polls_by_url <- Sys.glob(file.path(EXTRACTED, "*", "*.json")) %>%
    map(~ jsonlite::fromJSON(.x, simplifyVector = FALSE)$poll) %>%
    { tibble(url = map_chr(., "tables_url"), poll_id = map_chr(., "poll_id")) } %>%
    summarise(poll_id = str_c(sort(poll_id, method = "radix"), collapse = ";"), .by = url)
  seen <- load_seen()
  added <- load_manifest() %>%
    filter(!url %in% seen$url) %>%
    left_join(polls_by_url, by = "url") %>%
    transmute(pollster_id, url, source_page_url, published_at, sha256,
              status = if_else(is.na(poll_id), "skipped_or_duplicate", "ok"),
              poll_id = coalesce(poll_id, ""), first_seen = str_sub(fetched_at, 1, 10), extra = "")
  seen <- bind_rows(seen, added)
  save_seen(seen)
  cat(sprintf("files_seen.csv: %d files (%d became polls)\n", nrow(seen), sum(seen$status == "ok")))
}

# one newly discovered file: download it (unless archived already), parse it, and return the polls it
# became plus its files_seen row; NULL if the download failed (so it is retried next time)
check_file <- function(pid, mod, found, man, today) {
  row <- if (!is.null(man) && found$url %in% man$url) filter(man, url == found$url) else
    tryCatch(archive(pid, found$url, found$page_url, found$published_at), error = function(e) e)
  if (inherits(row, "error")) {
    log_error(pid, found$url, conditionMessage(row))
    cat(sprintf("  ! download failed %s: %s\n", found$url, conditionMessage(row)))
    return(NULL)
  }
  dir <- file.path(EXTRACTED, pid)
  before <- list.files(dir, "\\.json$")
  status <- process(mod, found_meta(row, found))
  after <- list.files(dir, "\\.json$")
  made <- setdiff(after, before)
  if (!length(made) && status == "ok")      # it replaced a poll already there
    made <- keep(after, ~ identical(read_json_file(file.path(dir, .x))$poll$tables_url, found$url))
  polls <- map(made, function(f) {
    d <- read_json_file(file.path(dir, f))
    d$poll$extracted_json <- file.path("data", "extracted", pid, f)
    d
  })
  extra <- found[setdiff(names(found), c("url", "page_url", "published_at"))] %>%
    keep(has_value)
  list(polls = polls,
       seen = tibble(pollster_id = pid, url = found$url,
                     source_page_url = if (has_value(found$page_url)) found$page_url else "",
                     published_at = if (has_value(found$published_at)) found$published_at else "",
                     sha256 = row$sha256, status = status, poll_id = str_c(map_chr(polls, ~ .x$poll$poll_id), collapse = ";"),
                     first_seen = today, extra = if (length(extra)) json_text(extra, spaced = TRUE) else ""))
}

# one firm: discover files since its latest poll less the lookback, and check each one not seen before
check_firm <- function(pid, last, seen, man, lookback, dry) {
  mod <- SCRAPERS[[pid]]
  since <- if (!is.null(last)) iso(as.Date(last) - lookback) else DEFAULT_START
  cat(sprintf("== %s: checking files since %s (latest poll %s)\n", pid, since, last %||% "none"))
  found <- tryCatch(mod$discover(since), error = function(e) e)
  if (inherits(found, "error")) {
    log_error(pid, "discover", conditionMessage(found))
    cat(sprintf("  ! discovery failed: %s\n", conditionMessage(found)))
    return(list(pid = pid, summary = "discovery failed", progress = "check FAILED (see above)"))
  }
  found <- found %>%
    discard(~ .x$url %in% seen$url) %>%
    { .[!duplicated(map_chr(., "url"))] }
  if (dry) walk(found, ~ cat(sprintf("  new: %s\n", .x$url)))
  checked <- if (dry) list() else map(found, ~ check_file(pid, mod, .x, man, iso(Sys.Date())))
  polls <- list_c(map(checked, "polls")) %||% list()
  n_new <- length(found)
  if (pid == "yougov" && length(mod_flag(mod, "MISSING_PDF", NULL)) && !dry) {
    added <- yougov_tracker_weeks(mod, last)
    polls <- c(polls, added)
    n_new <- n_new + length(added)
  }
  list(pid = pid, polls = polls, seen = bind_rows(map(checked, "seen")),
       summary = sprintf("%d new file(s)", n_new),
       progress = if (!n_new) "nothing new" else sprintf("%d new file%s", n_new, if (n_new > 1) "s" else ""))
}

update_main <- function() {
  args <- commandArgs(TRUE)
  if ("--seed" %in% args) return(invisible(seed()))
  dry <- "--dry-run" %in% args
  lookback <- if ("--lookback" %in% args) as.integer(args[match("--lookback", args) + 1]) else 45L
  pids <- setdiff(args, c("--dry-run", "--lookback", if ("--lookback" %in% args) args[match("--lookback", args) + 1]))
  if (!length(pids)) pids <- names(SCRAPERS)
  if (!is.null(SCRAPERS$ipsos)) assign("USE_PAGES_SEEN", TRUE, envir = SCRAPERS$ipsos)
  seen <- load_seen(); latest <- latest_by_firm(); man <- load_manifest()
  t0 <- Sys.time()
  firms <- imap(pids, function(pid, i) {
    r <- check_firm(pid, latest[[pid]], seen, man, lookback, dry)
    bar <- str_c(strrep("#", i), strrep("-", length(pids) - i))
    cat(sprintf("[%s] %2d/%d  %s: %s (%.0fs so far)\n", bar, i, length(pids), firm_name(pid), r$progress,
                as.numeric(Sys.time() - t0, units = "secs")))
    flush.console()
    r
  })
  new_polls <- list_c(map(firms, "polls")) %||% list()
  if (!dry) {
    merge_polls(new_polls)
    save_seen(bind_rows(seen, map(firms, "seen")))
    if (!is.null(SCRAPERS$ipsos) && exists("save_pages_seen", envir = SCRAPERS$ipsos)) SCRAPERS$ipsos$save_pages_seen()
  }
  cat("\nSummary:\n")
  walk(firms, ~ cat(sprintf("  %-13s %s\n", .x$pid, .x$summary)))
  if (length(new_polls)) {
    cat("\nNew or updated polls:\n")
    new_polls[order(map_chr(new_polls, ~ .x$poll$fieldwork_end), method = "radix")] %>%
      walk(~ cat(sprintf("  %-32s %s\n", .x$poll$poll_id, top5(.x$headline))))
  } else if (!dry) cat("\nNo new polls.\n")
}

if (sys.nframe() == 0) update_main()
