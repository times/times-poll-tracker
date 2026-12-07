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
SCRAPERS <- Filter(Negate(is.null), lapply(setNames(SCRAPER_ORDER, SCRAPER_ORDER), function(p) if (exists(p)) get(p) else NULL))
ERRLOG <- file.path(dirname(EXTRACTED), "errors.log")

log_error <- function(pid, url, msg) {
  cat(sprintf("%s\t%s\t%s\t%s\n", format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), pid, url, msg), file = ERRLOG, append = TRUE)
}
mod_flag <- function(mod, name, default) if (exists(name, envir = mod, inherits = FALSE)) get(name, envir = mod) else default
set_poll_id <- function(d, pid) {
  d$poll$poll_id <- pid
  for (k in c("questions", "options", "results", "headline")) d[[k]] <- lapply(d[[k]], function(r) { r$poll_id <- pid; r })
  d
}
UPDATED <- "(?i)updat|correct|revis"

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
  if (mod_flag(mod, "PUBLISHED_IS_BOUND", FALSE)) d$poll <- pyset(d$poll, "published_date", NULL)   # only an upper bound
  pid <- d$poll$poll_id
  d <- set_poll_id(d, pid)
  out <- file.path(EXTRACTED, mod$PID, paste0(pid, ".json"))
  fname <- tail(strsplit(meta$url, "/", fixed = TRUE)[[1]], 1)
  if (file.exists(out)) {
    old <- read_json_file(out)
    newer <- grepl(UPDATED, d$poll$tables_url, perl = TRUE)
    older <- grepl(UPDATED, old$poll$tables_url, perl = TRUE)
    if (old$poll$tables_url != d$poll$tables_url && older && !newer) {
      cat(sprintf("  = %s: kept the updated file, skipped %s\n", pid, fname)); return("skipped")
    }
    if (identical(old$poll$extraction_status, "headline_only") && !identical(d$poll$extraction_status, "headline_only")) {
      cat(sprintf("  = %s: full tables replace the headline-only figures from the tracker download\n", pid))
    } else if (old$poll$tables_url != d$poll$tables_url && newer && !older) {
      d$poll$notes <- py_strip(paste0(if (is.null(d$poll$notes)) "" else d$poll$notes, sprintf(" Supersedes %s.", old$poll$tables_url)))
    } else if (old$poll$tables_url != d$poll$tables_url) {
      hl1 <- function(h) { v <- vapply(h, function(x) pyround(as.numeric(x$pct_from_tables), 1), 0); names(v) <- vapply(h, function(x) x$party_code, ""); v[order(names(v))] }
      if (identical(hl1(old$headline), hl1(d$headline))) {
        cat(sprintf("  = %s: duplicate upload, kept first (%s)\n", pid, fname)); return("skipped")
      }
      pid2 <- paste0(pid, "-b")
      cat(sprintf("  ? %s: a second, different file has the same fieldwork end; saved as %s\n", pid, pid2))
      d$poll$notes <- py_strip(paste0(if (is.null(d$poll$notes)) "" else d$poll$notes,
                                      sprintf(" Same fieldwork end as %s; check which is the published poll.", pid)))
      d <- set_poll_id(d, pid2)
    }
  }
  write_extracted(d)
  h <- d$headline
  if (length(h)) {
    v <- vapply(h, function(x) as.numeric(x$pct_from_tables), 0); k <- vapply(h, function(x) x$party_code, "")
    o <- order(-v)[seq_len(min(5, length(v)))]
    hl <- paste(sprintf("%s %.0f", k[o], v[o]), collapse = ", ")
  } else hl <- ""
  cat(sprintf("  + %s  %s\n", d$poll$poll_id, hl))
  "ok"
}

run_pollster <- function(pid, since = "2026-01-01", reparse = FALSE) {
  mod <- SCRAPERS[[pid]]
  cat(sprintf("== %s\n", pid))
  counts <- c(ok = 0, skipped = 0, error = 0)
  metas <- list()
  if (reparse) {
    unlink(list.files(file.path(EXTRACTED, pid), "\\.json$", full.names = TRUE))
    m <- load_manifest()
    m <- m[m$pollster_id == pid & !grepl("tracker_", m$path, fixed = TRUE), ]
    m <- m[order(m$published_at, method = "radix"), ]
    metas <- lapply(seq_len(nrow(m)), function(i) as.list(m[i, ]))
  } else {
    for (found in mod$discover(since)) {
      row <- tryCatch(archive(pid, found$url, found$page_url, found$published_at), error = function(e) e)
      if (inherits(row, "error")) {
        log_error(pid, found$url, conditionMessage(row))
        cat(sprintf("  ! download failed %s: %s\n", found$url, conditionMessage(row)))
        counts["error"] <- counts["error"] + 1; next
      }
      meta <- as.list(row)
      for (k in setdiff(names(found), "url")) meta[[k]] <- found[[k]]
      meta <- pyset(meta, "page_url", found$page_url); meta <- pyset(meta, "published_at", found$published_at)
      metas[[length(metas) + 1]] <- meta
    }
  }
  for (meta in metas) {
    if (!("page_url" %in% names(meta))) meta <- pyset(meta, "page_url", meta$source_page_url)
    r <- process(mod, meta)
    counts[r] <- counts[r] + 1
  }
  if (pid == "yougov" && exists("yougov_tracker")) yougov_tracker(reparse)
  cat(sprintf("   %s: {'ok': %d, 'skipped': %d, 'error': %d}\n", pid, counts["ok"], counts["skipped"], counts["error"]))
  invisible(counts)
}

# Backfill YouGov weeks with no results PDF from the tracker spreadsheet, and check the PDF
# headlines against it (tracker 'Other' = PDF RB + YP + OTH)
yougov_tracker <- function(reparse) {
  if (reparse) {
    m <- load_manifest()
    rows <- m[grepl("tracker_voting-intention", m$path, fixed = TRUE), ]
    if (!nrow(rows)) return(invisible())
    meta <- as.list(rows[order(rows$path, method = "radix"), ][nrow(rows), ])
  } else meta <- as.list(SCRAPERS$yougov$fetch_tracker())
  have <- list()
  for (f in list.files(file.path(EXTRACTED, "yougov"), "\\.json$", full.names = TRUE)) {
    d <- read_json_file(f)
    if (d$poll$extraction_status != "headline_only")
      have[[d$poll$fieldwork_end]] <- setNames(lapply(d$headline, `[[`, "pct_from_tables"), vapply(d$headline, `[[`, "", "party_code"))
  }
  out <- SCRAPERS$yougov$parse_tracker(file.path(REPO, meta$path), meta, names(have))
  for (d in out$polls) write_extracted(d)
  bad <- list()
  for (date in names(out$checks)) {
    t <- out$checks[[date]]; pdf <- have[[date]]
    oth <- 0; for (k in c("OTH", "RB", "YP")) if (!is.null(pdf[[k]])) oth <- oth + pdf[[k]]
    pdf <- pdf[setdiff(names(pdf), c("OTH", "RB", "YP"))]; pdf$OTH <- oth
    # OTH is a sum of three separately rounded PDF figures, so allow 1.5pt there
    diff <- list()
    for (k in union(names(t), names(pdf))) {
      a <- if (is.null(t[[k]])) 0 else t[[k]]; b <- if (is.null(pdf[[k]])) 0 else pdf[[k]]
      if (abs(a - b) > (if (k == "OTH") 1.5 else 0.5)) diff[[k]] <- c(a, b)
    }
    if (length(diff)) bad[[date]] <- diff
  }
  cat(sprintf("  tracker: %d headline-only weeks added; %d/%d PDF polls match the tracker\n",
              length(out$polls), length(out$checks) - length(bad), length(out$checks)))
  for (date in names(bad))
    cat(sprintf("    mismatch %s: {%s}\n", date, paste(sprintf("'%s': (%s, %s)", names(bad[[date]]),
        vapply(bad[[date]], function(z) pyfloat(z[1]), ""), vapply(bad[[date]], function(z) pyfloat(z[2]), "")), collapse = ", ")))
}

main <- function() {
  args <- commandArgs(TRUE)
  reparse <- "--reparse" %in% args
  since <- if ("--since" %in% args) args[match("--since", args) + 1] else "2026-01-01"
  pids <- setdiff(args, c("--reparse", "--since", since))
  if (!length(pids)) pids <- names(SCRAPERS)
  for (pid in pids) run_pollster(pid, since, reparse)
}

if (sys.nframe() == 0) main()
