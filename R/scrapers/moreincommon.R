# More in Common weekly GB voting intention.
#
# Discovery: the polling-tables listing (by title) and the WordPress media API (every upload is listed
# with its date). Keep .xlsx files whose name mentions voting intention, minus the Northern Ireland /
# Scotland / Wales / MRP variants. The workbook decides: only files with a 'votingintention (headline)'-
# style sheet are parsed.

moreincommon <- local({
  PID <- "moreincommon"
  SCRAPER <- "moreincommon@0.1"
  FIX_OLD_DATES <- FALSE   # media API dates are upload dates; old polls get re-uploaded
  MEDIA <- paste0("https://www.moreincommon.org.uk/wp-json/wp/v2/media?search=%s&per_page=100&page=%d",
                  "&after=%sT00:00:00&_fields=id,date,slug,source_url")
  EXCLUDE <- paste0("(?i)northern-ireland|scotland|scottish|wales|welsh|senedd|mrp|london|mayoral|seat|constituenc|members|",
                    "hypothetical|burnham|if-|pop-music|supermarket|milk|segment|school|sexuality|gender-education|",
                    "behind-the|summer|sultana|corbyn|referendum|2023")
  LISTING <- "https://www.moreincommon.org.uk/polling-tables/"
  MONTH_ALT <- "January|February|March|April|May|June|July|August|September|October|November|December"
  LISTING_TITLE <- "(?i)voting intention|trackers|100 days"
  .listing_html <- NULL
  listing_html <- function() {
    if (is.null(.listing_html)) .listing_html <<- resp_body_string(http_get(LISTING))
    .listing_html
  }
  matches <- function(rx, text) {
    m <- gregexpr(rx, text, perl = TRUE)[[1]]
    if (m[1] == -1) return(list())
    st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
    lapply(seq_along(m), function(k) vapply(seq_len(ncol(st)), function(g)
      if (st[k, g] > 0 && ln[k, g] >= 0 && st[k, g] != -1) substr(text, st[k, g], st[k, g] + ln[k, g] - 1) else "", ""))
  }
  # url -> list(fieldwork text, year) from the polling-tables page (for workbooks without a cover sheet)
  .listing <- NULL
  listing_dates <- function() {
    if (is.null(.listing)) {
      out <- list(); year <- NA
      rx <- sprintf("(?s)(?:(%s) (\\d{4}))|href=\"([^\"]+\\.xlsx)\"(.*?)<p>\\s*\\(([^)]*)\\)\\s*</p>", MONTH_ALT)
      for (m in matches(rx, listing_html())) {
        if (nzchar(m[2])) year <- as.integer(m[2])
        else if (nzchar(m[3]) && !is.na(year)) out[[m[3]]] <- list(m[5], year)
      }
      .listing <<- out
    }
    .listing
  }
  listing_items <- function() {
    year <- NA; out <- list()
    rx <- sprintf("(?s)(?:(%s) (\\d{4}))|href=\"([^\"]+\\.xlsx)\"[^>]*>.*?<h5>\\s*(.*?)\\s*(?:<div|</h5>).*?<p>\\s*\\(([^)]*)\\)\\s*</p>", MONTH_ALT)
    for (m in matches(rx, listing_html())) {
      if (nzchar(m[2])) year <- as.integer(m[2])
      else if (nzchar(m[3]) && !is.na(year)) out[[length(out) + 1]] <- list(url = m[3], title = gsub("\\s+", " ", m[4]), fw = m[5], year = year)
    }
    out
  }

  discover <- function(since) {
    seen <- character(0); found <- list()
    for (it in listing_items()) {
      base <- tail(strsplit(it$url, "/", fixed = TRUE)[[1]], 1)
      if (!grepl(LISTING_TITLE, it$title, perl = TRUE) || grepl(EXCLUDE, base, perl = TRUE)) next
      d <- tryCatch(parse_fieldwork(it$fw, default_year = it$year), error = function(e) NULL)
      if (is.null(d) || iso(d$end) < since) next
      up <- regmatches(it$url, regexec("/uploads/(\\d{4})/(\\d{2})/", it$url))[[1]]
      seen <- c(seen, it$url)
      found[[length(found) + 1]] <- list(url = it$url, page_url = LISTING,
                                         published_at = if (length(up)) sprintf("%s-%s-28", up[2], up[3]) else iso(d$end))
    }
    for (q in c("voting", "intention")) {
      page <- 1
      repeat {
        r <- http_get(sprintf(MEDIA, q, page, since))
        items <- tryCatch(resp_body_json(r), error = function(e) NULL)
        if (!is.list(items) || !length(items) || !is.null(names(items))) break
        for (it in items) {
          u <- it$source_url
          if (u %in% seen || !grepl("\\.xlsx$", tolower(u)) || grepl(EXCLUDE, u, perl = TRUE)) next
          if (!grepl("(?i)voting.?intention|votingintention", u, perl = TRUE)) next
          seen <- c(seen, u)
          found[[length(found) + 1]] <- list(url = u, page_url = LISTING, published_at = substr(it$date, 1, 10))
        }
        tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages")))
        if (is.na(tp)) tp <- 1
        if (page >= tp) break
        page <- page + 1
      }
    }
    found
  }

  find_sheet <- function(names, pats, exclude = NULL) {
    for (n in names) {
      l <- tolower(n)
      if (all(vapply(pats, function(p) grepl(p, l, perl = TRUE), TRUE)) && !(!is.null(exclude) && grepl(exclude, l, perl = TRUE))) return(n)
    }
    NULL
  }
  question_of <- function(grid, sheet) {
    t <- grid$header_text[tolower(py_strip(grid$header_text)) != tolower(py_strip(sheet))]
    if (length(t)) t[1] else NULL
  }

  parse <- function(path, meta) {
    base <- tail(strsplit(meta$url, "/", fixed = TRUE)[[1]], 1)
    if (grepl(EXCLUDE, base, perl = TRUE)) return(NULL)   # regional, hypothetical or special-topic VI
    wb <- xl_open(path); on.exit(xl_close(wb))
    sn <- wb$sheets
    hl <- find_sheet(sn, c("voting", "headline"))
    if (is.null(hl)) return(NULL)                           # not a standard VI release
    first <- sn[1]
    has_cover <- !grepl("(?i)likelihood|voting", first, perl = TRUE)
    cv <- if (has_cover) cover_lookup(xl_sheet(wb, first)) else list(kv = list(), texts = character(0))
    kv <- cv$kv; texts <- cv$texts
    fw <- kv_first(kv, "fieldwork")
    fw_true <- !is.null(fw) && !(is.character(fw) && !nzchar(fw)) && !(is.numeric(fw) && fw == 0) && !(is.logical(fw) && !fw)
    fw_s <- py_str_value(fw)
    date_note <- NULL
    lt <- listing_dates()[[meta$url]]
    pub_year <- as.integer(substr(meta$published_at, 1, 4))
    if (fw_true && grepl("\\b(19|20)\\d{2}\\b", fw_s, perl = TRUE)) d <- parse_fieldwork(fw_s, default_year = pub_year)
    else if (fw_true && !is.null(lt)) {
      d <- parse_fieldwork(lt[[1]], default_year = lt[[2]])
      date_note <- sprintf("Cover gives '%s' with no year; year from the polling-tables listing ('%s', %d).", fw_s, lt[[1]], lt[[2]])
    } else if (fw_true) {
      d <- parse_fieldwork(fw_s, default_year = pub_year)
      date_note <- sprintf("Cover gives '%s' with no year and the file isn't on the polling-tables listing; year assumed.", fw_s)
    } else {
      if (is.null(lt)) stop("no fieldwork dates in workbook or on the polling-tables page")
      d <- parse_fieldwork(lt[[1]], default_year = lt[[2]])
      date_note <- sprintf("Fieldwork dates from the polling-tables listing ('%s'), not the workbook.", lt[[1]])
    }
    if (is.null(d)) stop("no dates in fieldwork text")
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    pop <- kv_first(kv, "population"); pop_s <- if (is.null(pop)) "" else py_str_value(pop)

    s_first <- find_sheet(sn, "^votingintention$")
    if (is.null(s_first)) s_first <- find_sheet(sn, "voting.*raw")
    if (is.null(s_first)) s_first <- find_sheet(sn, "voting", exclude = "headline|forced|squeeze|likely")
    plan <- list(list(find_sheet(sn, "likelihood"), "turnout"), list(s_first, "vi_first"),
                 list(find_sheet(sn, "voting.*likely"), "vi_turnout_filtered"),
                 list(find_sheet(sn, "forced|squeeze"), "vi_squeeze"), list(hl, "vi_headline_derived"))
    plan <- Filter(function(p) !is.null(p[[1]]), plan)
    questions <- list(); options <- list(); results <- list(); headline <- list(); hl_grid <- NULL
    for (order in seq_along(plan)) {
      sheet <- plan[[order]][[1]]; stage <- plan[[order]][[2]]
      g <- parse_grid(xl_sheet(wb, sheet))
      questions[[length(questions) + 1]] <- list(poll_id = poll_id, question_ref = sheet, stage = stage,
                                                 wording = question_of(g, sheet), base_text = NULL,
                                                 order_in_questionnaire = order, weight_name = g$weight_name)
      rec <- grid_to_records(poll_id, sheet, stage, g)
      options <- c(options, rec$options); results <- c(results, rec$results)
      if (stage == "vi_headline_derived") { hl_grid <- g; headline <- headline_from_grid(g) }
    }
    ss <- kv_first(kv, "sample size")
    ssn <- if (is.null(ss)) NA else cell_num(if (is.character(ss)) "s" else if (is.logical(ss)) "b" else "f",
                                             py_str_value(ss), if (is.numeric(ss)) ss else NA)
    ssi <- if (is.na(ssn) || ssn == 0) NULL else { v <- trunc(ssn); if (v == 0) NULL else as.integer(v) }
    sd <- kv_first(kv, "sample detail")
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at,
      geography_sampled = if (grepl("GB", pop_s, fixed = TRUE)) "GB" else if (grepl("UK", pop_s, fixed = TRUE)) "UK" else "GB",
      sample_size_total = ssi,
      sample_size_vi_unweighted = if (!is.null(hl_grid) && length(hl_grid$n_unweighted)) as.integer(trunc(hl_grid$n_unweighted[1])) else NULL,
      weighting_text = if (is.null(sd)) NULL else py_str_value(sd),
      turnout_text = find_text(texts, "^Turnout model"),
      dk_text = find_text(texts, "Undecided voters are asked"),
      headline_table_ref = hl, headline_definition_text = find_text(texts, "^Turnout model"),
      headline_method = "squeeze_plus_model",
      methodology_text = paste(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (fw_true) fw_s else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER, notes = date_note)
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(headline), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = headline[[k]])))
  }
  environment()
})
