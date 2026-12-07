# Freshwater Strategy monthly UK polling for City AM.
#
# Discovery: WordPress media API, files Data-Tables-City-AM-Freshwater-Strategy-UK-Polling-DDMMYY.xlsx.
# One 'Tables' sheet; each table follows a 'Back to TOC' row. VI chain: raw question ->
# 'Vote Intentions (squeezed)' -> 'Vote Intentions (squeezed) VALID' (headline, GB only, 9-10 LTV).

freshwater <- local({
  PID <- "freshwater"
  SCRAPER <- "freshwater@0.1"
  MEDIA <- "https://freshwaterstrategy.com/wp-json/wp/v2/media?search=City-AM&per_page=100&page=%d&after=%sT00:00:00&_fields=id,date,source_url"

  discover <- function(since) {
    page <- 1; out <- list()
    repeat {
      r <- http_get(sprintf(MEDIA, page, since))
      items <- tryCatch(resp_body_json(r), error = function(e) NULL)
      if (!is.list(items) || !length(items) || !is.null(names(items))) return(out)
      for (it in items) {
        u <- it$source_url
        if (grepl("(?i)City-AM.*UK.*\\.xlsx$", u, perl = TRUE))
          out[[length(out) + 1]] <- list(url = u, page_url = "https://freshwaterstrategy.com/insights-media/", published_at = substr(it$date, 1, 10))
      }
      tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
      if (page >= tp) return(out)
      page <- page + 1
    }
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!("Tables" %in% wb$sheets)) return(NULL)
    ms <- wb$sheets[startsWith(tolower(wb$sheets), "method")]
    texts <- if (length(ms)) vapply(Filter(is.character, sheet_cells(xl_sheet(wb, ms[1]))), py_strip, "") else character(0)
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
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    S <- xl_sheet(wb, "Tables")
    is_title <- function(S, i) i >= 2 && S$type[i - 1, 1] == "s" && S$str[i - 1, 1] == "Back to TOC" && S$type[i, 1] == "s"
    tables <- parse_stacked(S, is_title, headerless_total_col = 1)
    strip_ <- function(s) py_strip(sub("\\s+by CAM-FS CROSSBREAKS\\s*$", "", s, perl = TRUE))
    plan <- list()
    for (t in tables) {
      q <- strip_(t$title); st <- NULL
      if (grepl("(?i)how likely", q, perl = TRUE) && grepl("(?i)vote", q, perl = TRUE)) st <- "turnout"
      else if (grepl("(?i)who would you vote for\\?( \\(GB only\\))?$", q, perl = TRUE)) st <- "vi_first"
      else if (grepl("(?i)Vote Intentions", q, perl = TRUE) && grepl("(?i)valid", q, perl = TRUE)) st <- "vi_headline_derived"
      else if (grepl("(?i)Vote Intentions", q, perl = TRUE)) st <- "vi_intermediate"
      if (!is.null(st)) plan[[length(plan) + 1]] <- list(t, st, q)
    }
    if (!any(vapply(plan, function(p) p[[2]] == "vi_headline_derived", TRUE))) return(NULL)
    questions <- list(); options <- list(); results <- list(); head_ <- list(); hl <- NULL
    for (order in seq_along(plan)) {
      t <- plan[[order]][[1]]; stage <- plan[[order]][[2]]; q <- plan[[order]][[3]]
      ref <- gsub("^_+|_+$", "", substr(gsub("(*UCP)\\W+", "_", q, perl = TRUE), 1, 40))
      f <- t$texts[startsWith(tolower(t$texts), "filter")]
      filt <- if (length(f)) f[1] else NULL
      questions[[order]] <- list(poll_id = poll_id, question_ref = ref, stage = stage,
                                 wording = if (stage %in% c("turnout", "vi_first")) q else NULL,
                                 base_text = filt, order_in_questionnaire = order)
      rec <- stacked_to_records(poll_id, ref, stage, t)
      options <- c(options, rec$options); results <- c(results, rec$results)
      if (stage == "vi_headline_derived") {
        hl <- list(t = t, ref = ref, filt = filt)
        for (o in t$options) {
          code <- party_code1(o$label)
          if (!is.na(code) && !(code %in% c("DK", "WNV", "REFUSED")) && length(o$pct)) {
            p <- o$pct[1]; add <- if (is.na(p) || p == 0) 0L else p
            prev <- if (is.null(head_[[code]])) 0L else head_[[code]]
            head_[[code]] <- if (is.integer(prev) && is.integer(add)) 0L else pyround(prev + add, 4)
          }
        }
      }
    }
    t <- hl$t
    poll <- new_poll(
      PID, poll_id = poll_id, client = "City AM", commissioner_type = "media",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), fieldwork_text = fw,
      published_date = meta$published_at, geography_sampled = if (py_truthy(samp) && grepl("UK", samp, fixed = TRUE)) "UK" else "GB",
      geography_vi_base = "GB", sample_size_total = n,
      sample_size_vi_unweighted = if (length(t$n_unweighted)) as.integer(trunc(t$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(t$n_weighted)) or_null(t$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Weighting"), turnout_text = hl$filt,
      dk_text = find_text(texts, "^Voting Intention Adjustments"),
      headline_table_ref = hl$ref, headline_definition_text = hl$filt, headline_method = "squeeze_then_exclude",
      methodology_text = paste(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = "Sample is UK adults; VI tables filtered to GB and 9-10/10 likelihood to vote.")
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(head_), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = head_[[k]])))
  }
  environment()
})
