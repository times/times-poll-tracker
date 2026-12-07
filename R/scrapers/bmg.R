# BMG Research / The i Paper monthly voting intention.
#
# Discovery: WordPress media API (omnibus tables for the i). Tables are stacked in one 'Tables' sheet
# (WinCross layout: counts, proportions, significance letters); the methodology sheet gives fieldwork,
# sample and adjustments.

bmg <- local({
  PID <- "bmg"
  SCRAPER <- "bmg@0.1"
  MEDIA <- "https://bmgresearch.com/wp-json/wp/v2/media?search=%s&per_page=100&page=%d&after=%sT00:00:00&_fields=id,date,source_url"

  discover <- function(since) {
    seen <- character(0); out <- list()
    for (q in c("the-i", "for-the-i", "i-paper", "omni", "voting-intention")) {
      page <- 1
      repeat {
        r <- http_get(sprintf(MEDIA, q, page, since))
        items <- tryCatch(resp_body_json(r), error = function(e) NULL)
        if (!is.list(items) || !length(items) || !is.null(names(items))) break
        for (it in items) {
          u <- it$source_url
          if (u %in% seen || !endsWith(tolower(u), ".xlsx") || !grepl("(?i)omni|the-i|voting", u, perl = TRUE)) next
          seen <- c(seen, u)
          out[[length(out) + 1]] <- list(url = u, page_url = "https://bmgresearch.com/news/", published_at = substr(it$date, 1, 10))
        }
        tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
        if (page >= tp) break
        page <- page + 1
      }
    }
    out
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!("Tables" %in% wb$sheets)) return(NULL)
    ms <- wb$sheets[startsWith(tolower(wb$sheets), "method")]
    msheet <- if (length(ms)) ms[1] else wb$sheets[1]
    texts <- vapply(Filter(is.character, sheet_cells(xl_sheet(wb, msheet))), py_strip, "")
    fw <- find_text(texts, "^Fieldwork dates")
    if (!py_truthy(fw)) return(NULL)
    fw <- sub("(?i)^Fieldwork dates:\\s*", "", fw, perl = TRUE)
    d <- parse_fieldwork(fw, default_year = as.integer(substr(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", fw))
    samp <- find_text(texts, "^Sample:")
    n <- NULL
    if (py_truthy(samp)) {
      m <- regmatches(samp, regexpr("[\\d,]+", samp, perl = TRUE))
      if (!length(m)) stop("no sample size")
      n <- as.integer(gsub("\\D", "", m, perl = TRUE))
    }
    geo <- if (py_truthy(samp) && grepl("GB", samp, fixed = TRUE)) "GB" else if (py_truthy(samp) && grepl("UK", samp, fixed = TRUE)) "UK" else "GB"
    poll_id <- sprintf("%s-%s", PID, iso(d$end))

    S <- xl_sheet(wb, "Tables")
    tables <- parse_stacked(S, function(S, i) ncol(S$type) > 1 && S$type[i, 2] == "s" && grepl("^Table \\d+$", py_strip(S$str[i, 2]), perl = TRUE))
    for (k in seq_along(tables)) {
      t <- tables[[k]]
      q <- t$texts[grepl("(*UCP)^\\w+: ", t$texts, perl = TRUE)]
      t$question <- if (length(q)) q[1] else t$title
      b <- t$texts[startsWith(tolower(t$texts), "base")]
      t["base"] <- list(if (length(b)) py_strip(gsub(" ", " ", b[1], fixed = TRUE)) else NULL)
      tables[[k]] <- t
    }
    vi <- which(vapply(tables, function(t) grepl("^WouldVoteToday(Revised)?:", t$question, perl = TRUE), TRUE))
    if (!length(vi)) return(NULL)
    rem <- vi[vapply(vi, function(k) !is.null(tables[[k]]$base) && grepl("removed", tolower(tables[[k]]$base), fixed = TRUE), TRUE)]
    hl <- if (length(rem)) rem[1] else vi[length(vi)]
    plan <- list(); stages <- character(0)
    for (k in seq_along(tables)) {
      q <- tables[[k]]$question; st <- NULL
      if (grepl("(?i)^BMG_LHV|likely would you be to vote", q, perl = TRUE) && !("turnout" %in% stages)) st <- "turnout"
      else if (k == hl) st <- "vi_headline_derived"
      else if (startsWith(q, "WouldVoteTodayUnsure")) st <- "vi_squeeze"
      else if (k %in% vi) st <- if (!("vi_first" %in% stages)) "vi_first" else "vi_intermediate"
      if (!is.null(st)) { plan[[length(plan) + 1]] <- list(k, st); stages <- c(stages, st) }
    }
    questions <- list(); options <- list(); results <- list()
    for (order in seq_along(plan)) {
      t <- tables[[plan[[order]][[1]]]]; stage <- plan[[order]][[2]]
      sep <- regexpr(": ", t$question, fixed = TRUE)
      code <- if (sep > 0) substr(t$question, 1, sep - 1) else t$question
      wording <- if (sep > 0) substr(t$question, sep + 2, nchar(t$question)) else ""
      ref <- paste0(gsub(" ", "", t$title, fixed = TRUE), "_", code)   # e.g. Table7_WouldVoteTodayRevised
      questions[[order]] <- list(poll_id = poll_id, question_ref = ref, stage = stage, wording = py_strip(wording),
                                 base_text = t$base, order_in_questionnaire = order)
      rec <- stacked_to_records(poll_id, ref, stage, t)
      options <- c(options, rec$options); results <- c(results, rec$results)
    }
    H <- tables[[hl]]
    head_ <- list()
    for (o in H$options) {
      code <- party_code1(o$label)
      if (is.na(code) || code %in% c("DK", "WNV", "REFUSED") || !length(o$pct)) next
      p <- o$pct[1]; add <- if (is.na(p) || p == 0) 0L else p
      prev <- if (is.null(head_[[code]])) 0L else head_[[code]]
      head_[[code]] <- if (is.integer(prev) && is.integer(add)) 0L else pyround(prev + add, 4)
    }
    poll <- new_poll(
      PID, poll_id = poll_id, client = "The i Paper", commissioner_type = "media",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, geography_sampled = geo, geography_vi_base = geo,
      sample_size_total = n,
      sample_size_vi_unweighted = if (length(H$n_unweighted)) as.integer(trunc(H$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(H$n_weighted)) or_null(H$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Weighting"),
      turnout_text = NULL, dk_text = find_text(texts, "^Voting Intention Adjustments"),
      headline_table_ref = questions[[match("vi_headline_derived", stages)]]$question_ref,
      headline_definition_text = H$base, headline_method = "squeeze_then_past_vote",
      methodology_text = paste(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = find_text(texts, "^Electoral Registration Adjustment"))
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = head_[[k]])))
  }
  environment()
})
