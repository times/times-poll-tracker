# Fetch and parse new polls.
#
#     Rscript R/run.R                              # all scrapers, polls since 2026-01-01
#     Rscript R/run.R yougov opinium --since 2025-07-01
#     Rscript R/run.R --reparse                    # re-parse archived files only, no downloads
#
# Raw files go to data/raw/<pollster>/ (fetched once, hashed, in manifest.csv); one JSON per poll goes
# to data/extracted/<pollster>/. Then run R/build_tables.R.

source("R/common.R")
source("R/scrape.R")
for (f in list.files("R/scrapers", "\\.R$", full.names = TRUE)) source(f)

SCRAPER_ORDER <- c("yougov", "moreincommon", "findoutnow", "opinium", "survation", "bmg", "freshwater",
                   "trajectory", "ipsos", "deltapoll")
SCRAPERS <- SCRAPER_ORDER %>%
  set_names() %>%
  keep(~ exists(.x, envir = globalenv())) %>%       # each scraper file defines an environment named after its firm
  map(~ get(.x, envir = globalenv()))
ERRLOG <- file.path(dirname(EXTRACTED), "errors.log")
UPDATED <- "(?i)updat|correct|revis"           # a file name that says it replaces an earlier upload

log_error <- function(pid, url, msg) {
  cat(sprintf("%s\t%s\t%s\t%s\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), pid, url, msg), file = ERRLOG, append = TRUE)
}

# a setting a scraper may define (FIX_OLD_DATES, PUBLISHED_IS_BOUND), or the default
mod_flag <- function(mod, name, default) if (exists(name, envir = mod, inherits = FALSE)) get(name, envir = mod) else default

set_poll_id <- function(d, pid) {
  d$poll$poll_id <- pid
  for (k in c("questions", "options", "results", "headline")) d[[k]] <- map(d[[k]], ~ list_modify(.x, poll_id = pid))
  d
}

# the five largest parties of a headline, as "REF 29, LAB 19, ..."
top5 <- function(h) {
  if (!length(h)) return("")
  tibble(party = map_chr(h, "party_code"), pct = map_dbl(h, ~ as.numeric(.x$pct_from_tables))) %>%
    arrange(desc(pct)) %>%
    head(5) %>%
    with(str_c(sprintf("%s %.0f", party, pct), collapse = ", "))
}

# headline shares to 1dp, by party, for spotting a duplicate upload
headline_1dp <- function(h) {
  tibble(party = map_chr(h, "party_code"), pct = map_dbl(h, ~ round_to(as.numeric(.x$pct_from_tables), 1))) %>%
    arrange(party)
}

add_note <- function(poll, note) list_modify(poll, notes = trim(str_c(poll$notes %||% "", note)))

# parse one archived file and write its poll JSON; returns "ok", "skipped" or "error"
process <- function(mod, meta) {
  d <- tryCatch(mod$parse(file.path(REPO, meta$path), meta), error = function(e) e)
  if (inherits(d, "error")) {
    log_error(mod$PID, meta$url, conditionMessage(d))
    cat(sprintf("  ! %s parse failed: %s\n    %s\n", mod$PID, meta$url, conditionMessage(d)))
    return("error")
  }
  if (is.null(d)) { cat(sprintf("  - %s: not a standard VI file, skipped: %s\n", mod$PID, meta$url)); return("skipped") }
  d$poll <- apply_overrides(d$poll)
  if (!isTRUE(d$poll$overridden)) d$poll <- sanity_dates(d$poll, fix_old = mod_flag(mod, "FIX_OLD_DATES", TRUE))
  # a publication date that is only an upper bound is dropped once it has been used for the year check above;
  # the setting is TRUE for all of a firm's dates, or a function that picks out the ones to drop
  bound <- mod_flag(mod, "PUBLISHED_IS_BOUND", FALSE)
  if (is.function(bound)) bound <- bound(d$poll$published_date)
  if (isTRUE(bound)) d$poll <- set_field(d$poll, "published_date", NULL)
  pid <- d$poll$poll_id
  d <- set_poll_id(d, pid)
  out <- file.path(EXTRACTED, mod$PID, str_c(pid, ".json"))
  fname <- basename_url(meta$url)
  # a poll already extracted from another file: keep the corrected upload, drop duplicates, flag clashes
  if (file.exists(out)) {
    old <- read_json_file(out)
    other_file <- old$poll$tables_url != d$poll$tables_url
    newer <- str_detect(d$poll$tables_url, UPDATED)
    older <- str_detect(old$poll$tables_url, UPDATED)
    if (other_file && older && !newer) {
      cat(sprintf("  = %s: kept the updated file, skipped %s\n", pid, fname)); return("skipped")
    }
    if (identical(old$poll$extraction_status, "headline_only") && !identical(d$poll$extraction_status, "headline_only")) {
      cat(sprintf("  = %s: full tables replace the headline-only figures from the tracker download\n", pid))
    } else if (other_file && newer && !older) {
      d$poll <- add_note(d$poll, sprintf(" Supersedes %s.", old$poll$tables_url))
    } else if (other_file) {
      if (identical(headline_1dp(old$headline), headline_1dp(d$headline))) {
        cat(sprintf("  = %s: duplicate upload, kept first (%s)\n", pid, fname)); return("skipped")
      }
      pid2 <- str_c(pid, "-b")
      cat(sprintf("  ? %s: a second, different file has the same fieldwork end; saved as %s\n", pid, pid2))
      d$poll <- add_note(d$poll, sprintf(" Same fieldwork end as %s; check which is the published poll.", pid))
      d <- set_poll_id(d, pid2)
    }
  }
  write_extracted(d)
  cat(sprintf("  + %s  %s\n", d$poll$poll_id, top5(d$headline)))
  "ok"
}

# download a discovered file (once) and add what the scraper found to its manifest row; NULL if it failed
fetch <- function(pid, found) {
  row <- tryCatch(archive(pid, found$url, found$page_url, found$published_at), error = function(e) e)
  if (inherits(row, "error")) {
    log_error(pid, found$url, conditionMessage(row))
    cat(sprintf("  ! download failed %s: %s\n", found$url, conditionMessage(row)))
    return(NULL)
  }
  found_meta(row, found)
}

# a manifest row plus everything the scraper's discover() said about the file
found_meta <- function(row, found) {
  as.list(row) %>%
    list_modify(!!!found[setdiff(names(found), "url")]) %>%
    list_modify(page_url = found$page_url, published_at = found$published_at)
}

run_pollster <- function(pid, since = "2026-01-01", reparse = FALSE) {
  mod <- SCRAPERS[[pid]]
  cat(sprintf("== %s\n", pid))
  if (reparse) {
    unlink(list.files(file.path(EXTRACTED, pid), "\\.json$", full.names = TRUE))
    fetched <- load_manifest() %>%
      filter(pollster_id == pid, !str_detect(path, fixed("tracker_"))) %>%
      arrange(published_at) %>%
      pmap(list)
  } else {
    fetched <- map(mod$discover(since), ~ fetch(pid, .x))
  }
  status <- fetched %>%
    compact() %>%
    map_chr(function(meta) {
      if (!"page_url" %in% names(meta)) meta <- set_field(meta, "page_url", meta$source_page_url)
      process(mod, meta)
    })
  if (pid == "yougov" && exists("yougov_tracker")) yougov_tracker(reparse)
  counts <- c(ok = sum(status == "ok"), skipped = sum(status == "skipped"),
              error = sum(status == "error") + sum(map_lgl(fetched, is.null)))
  cat(sprintf("   %s: %d ok, %d skipped, %d errors\n", pid, counts["ok"], counts["skipped"], counts["error"]))
  invisible(counts)
}

# Backfill YouGov weeks with no results PDF from the tracker spreadsheet, and check the PDF
# headlines against it (tracker 'Other' = PDF RB + YP + OTH)
yougov_tracker <- function(reparse) {
  if (reparse) {
    latest <- load_manifest() %>%
      filter(str_detect(path, fixed("tracker_voting-intention"))) %>%
      arrange(path)
    if (!nrow(latest)) return(invisible())
    meta <- as.list(slice_tail(latest, n = 1))
  } else meta <- as.list(SCRAPERS$yougov$fetch_tracker())
  # fieldwork end -> party -> share, for every YouGov poll read from a PDF
  have <- list.files(file.path(EXTRACTED, "yougov"), "\\.json$", full.names = TRUE) %>%
    map(read_json_file) %>%
    discard(~ .x$poll$extraction_status == "headline_only") %>%
    reduce(function(acc, d) {
      acc[[d$poll$fieldwork_end]] <- set_names(map(d$headline, "pct_from_tables"), map_chr(d$headline, "party_code"))
      acc
    }, .init = list())
  out <- SCRAPERS$yougov$parse_tracker(file.path(REPO, meta$path), meta, names(have))
  walk(out$polls, write_extracted)
  # OTH is a sum of three separately rounded PDF figures, so allow 1.5pt there
  bad <- imap(out$checks, function(tracker, date) {
    pdf <- have[[date]]
    oth <- reduce(c("OTH", "RB", "YP"), ~ .x + (pdf[[.y]] %||% 0), .init = 0)
    pdf <- pdf[setdiff(names(pdf), c("OTH", "RB", "YP"))]
    pdf$OTH <- oth
    tibble(party = union(names(tracker), names(pdf))) %>%
      mutate(tracker = map_dbl(party, ~ tracker[[.x]] %||% 0),
             pdf = map_dbl(party, ~ pdf[[.x]] %||% 0)) %>%
      filter(abs(tracker - pdf) > if_else(party == "OTH", 1.5, 0.5))
  }) %>%
    keep(~ nrow(.x) > 0)
  cat(sprintf("  tracker: %d headline-only weeks added; %d/%d PDF polls match the tracker\n",
              length(out$polls), length(out$checks) - length(bad), length(out$checks)))
  iwalk(bad, function(d, date) {
    cat(sprintf("    mismatch %s: %s\n", date,
                str_c(sprintf("%s tracker %s, PDF %s", d$party, num_str(d$tracker), num_str(d$pdf)), collapse = "; ")))
  })
}

main <- function() {
  args <- commandArgs(TRUE)
  reparse <- "--reparse" %in% args
  since <- if ("--since" %in% args) args[match("--since", args) + 1] else "2026-01-01"
  pids <- setdiff(args, c("--reparse", "--since", since))
  if (!length(pids)) pids <- names(SCRAPERS)
  walk(pids, run_pollster, since = since, reparse = reparse)
}

if (sys.nframe() == 0) main()
