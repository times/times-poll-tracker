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
  if (!file.exists(SEEN)) return(setNames(data.frame(matrix(character(0), 0, length(SEEN_COLS))), SEEN_COLS))
  s <- read_chr(SEEN)
  last <- s[!duplicated(s$url, fromLast = TRUE), ]
  last[match(unique(s$url), last$url), ]
}
save_seen <- function(seen) {
  seen <- seen[order(seen$pollster_id, seen$published_at, seen$url, method = "radix"), SEEN_COLS]
  write_pycsv(seen, SEEN)
}

latest_by_firm <- function() {
  p <- outp("polls.csv")
  if (!file.exists(p)) return(list())
  r <- read_chr(p)
  r <- r[r$extraction_status != "headline_only" | r$pollster_id != "yougov", ]
  out <- list()
  for (i in seq_len(nrow(r))) out[[r$pollster_id[i]]] <- max(if (is.null(out[[r$pollster_id[i]]])) "" else out[[r$pollster_id[i]]], r$fieldwork_end[i])
  out
}

read_master <- function(name) { p <- outp(name); if (file.exists(p)) read_chr(p) else data.frame() }

# merge freshly extracted polls into the master CSVs (replace by poll_id)
merge_polls <- function(new_polls) {
  if (!length(new_polls)) return(invisible())
  ids <- unique(vapply(new_polls, function(d) d$poll$poll_id, ""))
  tables <- list("polls.csv" = lapply(new_polls, function(d) d$poll),
                 "headlines.csv" = do.call(c, lapply(new_polls, function(d) d$headline)),
                 "questions.csv" = do.call(c, lapply(new_polls, function(d) d$questions)),
                 "options.csv" = do.call(c, lapply(new_polls, function(d) d$options)))
  for (name in names(tables)) {
    old <- read_master(name); add <- tables[[name]]
    cols <- unique(c(names(old), unlist(lapply(add, names), use.names = FALSE)))
    if (nrow(old)) old <- old[!(old$poll_id %in% ids), , drop = FALSE]
    new <- if (length(add)) records_df(add, unique(unlist(lapply(add, names), use.names = FALSE))) else NULL
    rows <- rbindlist(list(old, new), fill = TRUE, use.names = TRUE)
    setDF(rows)
    for (k in setdiff(cols, names(rows))) rows[[k]] <- ""
    rows <- rows[, cols, drop = FALSE]
    rows[is.na(rows)] <- ""
    if (name == "polls.csv") rows <- rows[order(rows$fieldwork_end, rows$pollster_id, method = "radix"), , drop = FALSE]
    write_pycsv(rows, outp(name))
  }
  # wide headlines: rebuilt from the merged long table + polls
  polls <- read_master("polls.csv"); heads <- read_master("headlines.csv"); opts <- read_master("options.csv")
  by <- list(); by_gb <- list()
  pct <- pyround(parse_num_text(heads$pct_from_tables), 2)
  gb <- if ("pct_gb" %in% names(heads)) heads$pct_gb else rep("", nrow(heads))
  for (i in seq_len(nrow(heads))) {
    by[[heads$poll_id[i]]][[heads$party_code[i]]] <- pct[i]
    if (nzchar(gb[i])) by_gb[[heads$poll_id[i]]][[heads$party_code[i]]] <- pyround(parse_num_text(gb[i]), 2)
  }
  rb <- unique(opts$poll_id[opts$party_code == "RB"])
  wide <- lapply(seq_len(nrow(polls)), function(i) {
    p <- polls[i, ]
    row <- lapply(setNames(WIDE_FIELDS, WIDE_FIELDS), function(k) if (k %in% names(p)) p[[k]] else NULL)
    b <- by[[p$poll_id]]
    for (k in PARTIES) row <- pyset(row, k, if (is.null(b)) NULL else b[[k]])
    if (!is.null(by_gb[[p$poll_id]])) for (k in PARTIES) row <- pyset(row, paste0(k, "_gb"), by_gb[[p$poll_id]][[k]])
    row$rb_named <- p$poll_id %in% rb
    row
  })
  write_records(wide, outp("headlines_wide.csv"))
  # crosstabs: merged into the per-pollster-year files
  write_crosstabs(do.call(c, lapply(new_polls, function(d) d$results)), replace_ids = ids)
}

top5 <- function(h) {
  if (!length(h)) return("")
  v <- vapply(h, function(x) as.numeric(x$pct_from_tables), 0); k <- vapply(h, function(x) x$party_code, "")
  o <- order(-v)[seq_len(min(5, length(v)))]
  paste(sprintf("%s %.0f", k[o], v[o]), collapse = ", ")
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
  have <- vapply(list.files(file.path(EXTRACTED, "yougov"), "\\.json$", full.names = TRUE),
                 function(f) read_json_file(f)$poll$fieldwork_end, "")
  polls <- mod$parse_tracker(file.path(REPO, meta$path), meta, have)$polls
  out <- list()
  for (d in polls) {
    if (!is.null(last) && d$poll$fieldwork_end <= last) next
    write_extracted(d)
    d$poll$extracted_json <- file.path("data", "extracted", "yougov", paste0(d$poll$poll_id, ".json"))
    out[[length(out) + 1]] <- d
    cat(sprintf("  + %s  %s  (headline only, from YouGov's tracker download)\n", d$poll$poll_id, top5(d$headline)))
  }
  out
}

# --seed: record every archived file (and the poll it became) so the updater never re-fetches it
seed <- function() {
  by_url <- list()
  for (f in Sys.glob(file.path(EXTRACTED, "*", "*.json"))) {
    p <- jsonlite::fromJSON(f, simplifyVector = FALSE)$poll
    by_url[[p$tables_url]] <- c(by_url[[p$tables_url]], p$poll_id)
  }
  seen <- load_seen(); man <- load_manifest()
  add <- list()
  for (i in seq_len(NROW(man))) {
    m <- man[i, ]
    if (m$url %in% seen$url) next
    ids <- sort(by_url[[m$url]], method = "radix")
    g <- function(k) if (k %in% names(m) && !is.na(m[[k]])) m[[k]] else ""
    add[[length(add) + 1]] <- data.frame(pollster_id = m$pollster_id, url = m$url, source_page_url = g("source_page_url"),
      published_at = g("published_at"), sha256 = m$sha256, status = if (length(ids)) "ok" else "skipped_or_duplicate",
      poll_id = paste(ids, collapse = ";"), first_seen = substr(g("fetched_at"), 1, 10), extra = "")
  }
  seen <- do.call(rbind, c(list(seen), add))
  save_seen(seen)
  cat(sprintf("files_seen.csv: %d files (%d became polls)\n", nrow(seen), sum(seen$status == "ok")))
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
  today <- iso(Sys.Date())
  new_polls <- list(); summary <- list()
  total <- length(pids); t0 <- Sys.time()
  progress <- function(i, pid, msg) {
    bar <- paste0(strrep("#", i), strrep("-", total - i))
    cat(sprintf("[%s] %2d/%d  %s: %s (%.0fs so far)\n", bar, i, total, firm_name(pid), msg, as.numeric(Sys.time() - t0, units = "secs")))
    flush.console()
  }
  for (i in seq_along(pids)) {
    pid <- pids[i]; mod <- SCRAPERS[[pid]]
    last <- latest[[pid]]
    since <- if (!is.null(last)) iso(as.Date(last) - lookback) else DEFAULT_START
    cat(sprintf("== %s: checking files since %s (latest poll %s)\n", pid, since, if (is.null(last)) "none" else last))
    found_new <- 0
    cands <- tryCatch(mod$discover(since), error = function(e) e)
    if (inherits(cands, "error")) {
      log_error(pid, "discover", conditionMessage(cands))
      cat(sprintf("  ! discovery failed: %s\n", conditionMessage(cands)))
      summary[[length(summary) + 1]] <- c(pid, "discovery failed")
      progress(i, pid, "check FAILED (see above)")
      next
    }
    for (found in cands) {
      if (found$url %in% seen$url) next
      found_new <- found_new + 1
      if (dry) { cat(sprintf("  new: %s\n", found$url)); next }
      row <- if (!is.null(man) && found$url %in% man$url) man[man$url == found$url, ] else
        tryCatch(archive(pid, found$url, found$page_url, found$published_at), error = function(e) e)
      if (inherits(row, "error")) {
        log_error(pid, found$url, conditionMessage(row))
        cat(sprintf("  ! download failed %s: %s\n", found$url, conditionMessage(row)))
        next                                               # not recorded as seen, so retried next time
      }
      meta <- as.list(row)
      for (k in setdiff(names(found), "url")) meta <- pyset(meta, k, found[[k]])
      meta <- pyset(meta, "page_url", found$page_url); meta <- pyset(meta, "published_at", found$published_at)
      dir <- file.path(EXTRACTED, pid)
      before <- list.files(dir, "\\.json$")
      status <- process(mod, meta)
      after <- list.files(dir, "\\.json$")
      made <- setdiff(after, before)
      if (!length(made) && status == "ok")
        made <- after[vapply(after, function(f) identical(read_json_file(file.path(dir, f))$poll$tables_url, found$url), TRUE)]
      ids <- character(0)
      for (f in made) {
        d <- read_json_file(file.path(dir, f))
        d$poll$extracted_json <- file.path("data", "extracted", pid, f)
        new_polls[[length(new_polls) + 1]] <- d
        ids <- c(ids, d$poll$poll_id)
      }
      extra <- found[setdiff(names(found), c("url", "page_url", "published_at"))]
      extra <- Filter(py_truthy, extra)
      seen <- seen[seen$url != found$url, ]
      seen <- rbind(seen, data.frame(pollster_id = pid, url = found$url,
                                     source_page_url = if (py_truthy(found$page_url)) found$page_url else "",
                                     published_at = if (py_truthy(found$published_at)) found$published_at else "",
                                     sha256 = row$sha256, status = status, poll_id = paste(ids, collapse = ";"),
                                     first_seen = today, extra = if (length(extra)) to_pyjson(extra, py_default = TRUE) else "",
                                     stringsAsFactors = FALSE))
    }
    if (pid == "yougov" && length(mget("MISSING_PDF", envir = mod, ifnotfound = list(NULL))[[1]]) && !dry) {
      added <- yougov_tracker_weeks(mod, last)
      new_polls <- c(new_polls, added); found_new <- found_new + length(added)
    }
    summary[[length(summary) + 1]] <- c(pid, sprintf("%d new file(s)", found_new))
    progress(i, pid, if (!found_new) "nothing new" else sprintf("%d new file%s", found_new, if (found_new > 1) "s" else ""))
  }
  if (!dry) {
    merge_polls(new_polls)
    save_seen(seen)
    if (!is.null(SCRAPERS$ipsos) && exists("save_pages_seen", envir = SCRAPERS$ipsos)) SCRAPERS$ipsos$save_pages_seen()
  }
  cat("\nSummary:\n")
  for (s in summary) cat(sprintf("  %-13s %s\n", s[1], s[2]))
  if (length(new_polls)) {
    cat("\nNew or updated polls:\n")
    fe <- vapply(new_polls, function(d) d$poll$fieldwork_end, "")
    for (d in new_polls[order(fe, method = "radix")]) cat(sprintf("  %-32s %s\n", d$poll$poll_id, top5(d$headline)))
  } else if (!dry) cat("\nNo new polls.\n")
}

if (sys.nframe() == 0) update_main()
