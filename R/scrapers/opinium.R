# Opinium / Observer weekly voting intention.
#
# Discovery: WordPress media API; tables files are named VI-YYYY-MM-DD-...xlsx. Questions are located
# through the workbook's Index sheet (code -> question text), so a change of question codes between
# waves doesn't break the parser.

opinium <- local({
  PID <- "opinium"
  SCRAPER <- "opinium@0.1"
  MEDIA <- paste0("https://www.opinium.com/wp-json/wp/v2/media?search=%s&per_page=100&page=%d",
                  "&after=%sT00:00:00&_fields=id,date,slug,source_url,post")
  POST <- "https://www.opinium.com/wp-json/wp/v2/posts/%s?_fields=link"

  # Observer VI tables are named VI-YYYY-MM-DD-..., Observer-VI-YYYY-MM-DD-... or Opinium-Observer-Tables-...;
  # parse() keeps only workbooks with a HeadlineVI sheet
  discover <- function(since) {
    seen <- character(0); out <- list()
    for (q in c("VI-", "Observer")) {
      page <- 1
      repeat {
        r <- http_get(sprintf(MEDIA, utils::URLencode(q, reserved = TRUE), page, since))
        items <- tryCatch(resp_body_json(r), error = function(e) NULL)
        if (!is.list(items) || !length(items) || !is.null(names(items))) break
        for (it in items) {
          u <- it$source_url
          if (u %in% seen || !grepl("(?i)/(VI-\\d{4}-\\d{2}-\\d{2}|Observer-VI-\\d{4}|Opinium-Observer)[^/]*\\.xlsx$", u, perl = TRUE)) next
          seen <- c(seen, u)
          page_url <- NULL
          if (py_truthy(it$post)) page_url <- tryCatch(resp_body_json(http_get(sprintf(POST, it$post)))$link, error = function(e) NULL)
          out[[length(out) + 1]] <- list(url = u, page_url = if (py_truthy(page_url)) page_url else "https://www.opinium.com/polling-tables-archive/",
                                         published_at = substr(it$date, 1, 10))
        }
        tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
        if (page >= tp) break
        page <- page + 1
      }
    }
    out
  }

  index_of <- function(wb) {
    out <- list()
    if (!("Index" %in% wb$sheets)) return(out)
    S <- xl_sheet(wb, "Index")
    for (i in seq_len(nrow(S$type))) {
      f <- which(cell_filled(S$type[i, ], S$str[i, ]))
      if (length(f) >= 2 && S$type[i, f[1]] == "s" && S$str[i, f[1]] %in% wb$sheets)
        out[[S$str[i, f[1]]]] <- py_strip(S$str[i, f[2]])
    }
    out
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    idx <- index_of(wb)
    vi <- idx[grepl("^V\\d", names(idx), perl = TRUE)]
    find <- function(pat) { k <- which(grepl(pat, unlist(vi), ignore.case = TRUE, perl = TRUE)); if (length(k)) names(vi)[k[1]] else NULL }
    plan <- list(list(find("how likely .*vote|likelihood to vote"), "turnout"),
                 list(find("general election tomorrow, (for )?which party"), "vi_first"),
                 list(find("vote for another party"), "vi_second_screen"),
                 list(find("if you had to choose|leaning|inclined|forced"), "vi_squeeze"),
                 list(if ("HeadlineVI" %in% wb$sheets) "HeadlineVI" else find("^headline vi"), "vi_headline_derived"))
    plan <- Filter(function(p) !is.null(p[[1]]), plan)
    if (!any(vapply(plan, function(p) p[[2]] == "vi_headline_derived", TRUE))) return(NULL)
    cover <- if ("FRONT PAGE" %in% wb$sheets) "FRONT PAGE" else wb$sheets[1]
    cv <- cover_lookup(xl_sheet(wb, cover)); kv <- cv$kv; texts <- cv$texts
    fd <- kv_get(kv, "field dates")
    d <- parse_fieldwork(py_str_value(fd), default_year = as.integer(substr(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", py_str_value(fd)))
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    sample <- if ("sample" %in% names(kv)) py_str_value(kv[["sample"]]) else ""

    questions <- list(); options <- list(); results <- list(); headline <- list(); hl_grid <- NULL
    order <- 0L
    for (p in plan) {
      sheet <- p[[1]]; stage <- p[[2]]
      g <- tryCatch(parse_grid(xl_sheet(wb, sheet)), error = function(e) { if (stage == "vi_headline_derived") stop(e); NULL })
      if (is.null(g)) next
      order <- order + 1L
      qline <- if (length(g$header_text)) g$header_text[1] else idx[[sheet]]
      wording <- py_strip(sub("(*UCP)^Q:\\s*[\\w ()]+\\.\\s*", "", if (is.null(qline)) "" else qline, perl = TRUE))
      questions[[length(questions) + 1]] <- list(
        poll_id = poll_id, question_ref = sheet, stage = stage,
        wording = if (stage == "vi_headline_derived" || !nzchar(wording)) NULL else wording,
        base_text = if (length(g$bases)) g$bases[[1]]$text else NULL,
        order_in_questionnaire = order)
      rec <- grid_to_records(poll_id, sheet, stage, g)
      options <- c(options, rec$options); results <- c(results, rec$results)
      if (stage == "vi_headline_derived") { hl_grid <- g; headline <- headline_from_grid(g) }
    }
    hl_ref <- plan[[length(plan)]][[1]]
    ni <- Filter(function(r) r$question_ref == hl_ref && r$break_label == "Northern Ireland", results)
    observer <- !is.null(find_text(texts, "Observer"))
    w <- kv_get(kv, "weighting")
    poll <- new_poll(
      PID, poll_id = poll_id, client = if (observer) "The Observer" else NULL,
      commissioner_type = if (observer) "media" else "self",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), published_date = meta$published_at,
      geography_sampled = if (grepl("UK", sample, fixed = TRUE)) "UK" else "GB",
      geography_vi_base = if (!any(vapply(ni, function(r) py_truthy(r$n_unweighted_col), TRUE))) "GB" else "UK",
      sample_size_total = if (nzchar(sample)) as.integer(gsub("(*UCP)\\D", "", strsplit(py_strip(sample), PY_SPACE, perl = TRUE)[[1]][1], perl = TRUE)) else NULL,
      sample_size_vi_unweighted = if (!is.null(hl_grid) && length(hl_grid$n_unweighted)) as.integer(trunc(hl_grid$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (!is.null(hl_grid) && length(hl_grid$n_weighted)) or_null(hl_grid$n_weighted[1]) else NULL,
      weighting_text = if (py_truthy(w)) py_str_value(w) else NULL,
      headline_table_ref = hl_ref,
      headline_definition_text = if (!is.null(hl_grid) && length(hl_grid$bases)) hl_grid$bases[[1]]$text else NULL,
      headline_method = "exclude_dk",
      methodology_text = paste(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (py_truthy(fd)) py_str_value(fd) else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER)
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(headline), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = headline[[k]])))
  }
  environment()
})
