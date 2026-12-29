# More in Common weekly GB voting intention.
#
# Discovery: the polling-tables listing (by title) and the WordPress media API (every upload is listed
# with its date). Keep .xlsx files whose name mentions voting intention, minus the Northern Ireland /
# Scotland / Wales / MRP variants. The workbook decides: only files with a 'votingintention (headline)'-
# style sheet are parsed.

moreincommon <- local({
  PID <- "moreincommon"
  # the listing gives no publication date, so discover() uses the 28th of the upload month; those dates are
  # good enough for the year check, then dropped (the average assumes fieldwork end + 2 days)
  PUBLISHED_IS_BOUND <- function(date) str_ends(date, "-28")
  SCRAPER <- "moreincommon@0.1"
  FIX_OLD_DATES <- FALSE   # media API dates are upload dates; old polls get re-uploaded
  MEDIA <- str_c("https://www.moreincommon.org.uk/wp-json/wp/v2/media?search=%s&per_page=100&page=%d",
                 "&after=%sT00:00:00&_fields=id,date,slug,source_url")
  EXCLUDE <- str_c("(?i)northern-ireland|scotland|scottish|wales|welsh|senedd|mrp|london|mayoral|seat|constituenc|members|",
                   "hypothetical|burnham|if-|pop-music|supermarket|milk|segment|school|sexuality|gender-education|",
                   "behind-the|summer|sultana|corbyn|referendum|2023")
  LISTING <- "https://www.moreincommon.org.uk/polling-tables/"
  MONTH_ALT <- "January|February|March|April|May|June|July|August|September|October|November|December"
  LISTING_TITLE <- "(?i)voting intention|trackers|100 days"

  # the polling-tables page, fetched once per run
  .listing_html <- NULL
  listing_html <- function() {
    if (is.null(.listing_html)) .listing_html <<- resp_body_string(http_get(LISTING))
    .listing_html
  }

  # the files on the polling-tables page: url, title, fieldwork text ('(3-5 October)') and the year of
  # the 'Month YYYY' heading each sits under
  listing_items <- function() {
    rx <- sprintf("(?s)(?:(%s) (\\d{4}))|href=\"([^\"]+\\.xlsx)\"[^>]*>.*?<h5>\\s*(.*?)\\s*(?:<div|</h5>).*?<p>\\s*\\(([^)]*)\\)\\s*</p>", MONTH_ALT)
    m <- str_match_all(listing_html(), rx)[[1]]
    tibble(year = as.integer(m[, 3]), url = m[, 4], title = str_replace_all(m[, 5], "\\s+", " "), fw = m[, 6]) %>%
      fill(year) %>%
      filter(!is.na(url), !is.na(year))
  }

  # url -> fieldwork text and year, for workbooks without a cover sheet (a looser match than listing_items)
  .listing <- NULL
  listing_dates <- function() {
    if (is.null(.listing)) {
      rx <- sprintf("(?s)(?:(%s) (\\d{4}))|href=\"([^\"]+\\.xlsx)\"(.*?)<p>\\s*\\(([^)]*)\\)\\s*</p>", MONTH_ALT)
      m <- str_match_all(listing_html(), rx)[[1]]
      .listing <<- tibble(year = as.integer(m[, 3]), url = m[, 4], fw = m[, 6]) %>%
        fill(year) %>%
        filter(!is.na(url), !is.na(year))
    }
    .listing
  }

  discover <- function(since) {
    from_listing <- listing_items() %>%
      filter(str_detect(title, LISTING_TITLE), !str_detect(basename_url(url), EXCLUDE)) %>%
      mutate(d = map2(fw, year, ~ tryCatch(parse_fieldwork(.x, default_year = .y), error = function(e) NULL))) %>%
      filter(!map_lgl(d, is.null)) %>%
      mutate(end = map_chr(d, ~ iso(.x$end)),
             up_year = str_match(url, "/uploads/(\\d{4})/(\\d{2})/")[, 2],
             up_month = str_match(url, "/uploads/(\\d{4})/(\\d{2})/")[, 3],
             published_at = if_else(!is.na(up_year), sprintf("%s-%s-28", up_year, up_month), end)) %>%
      filter(end >= since)
    from_media <- c("voting", "intention") %>%
      map(function(q) wp_items(~ sprintf(MEDIA, q, .x, since))) %>%
      concat() %>%
      keep(~ str_ends(str_to_lower(.x$source_url), ".xlsx") && !str_detect(.x$source_url, EXCLUDE) &&
             str_detect(.x$source_url, "(?i)voting.?intention|votingintention")) %>%
      discard(~ .x$source_url %in% from_listing$url) %>%
      { .[!duplicated(map_chr(., "source_url"))] } %>%
      map(~ list(url = .x$source_url, page_url = LISTING, published_at = str_sub(.x$date, 1, 10)))
    c(map2(from_listing$url, from_listing$published_at, ~ list(url = .x, page_url = LISTING, published_at = .y)),
      from_media)
  }

  # the first sheet whose lower-case name matches every pattern (and not exclude), or NULL
  find_sheet <- function(names, pats, exclude = NULL) {
    detect(names, function(n) {
      l <- str_to_lower(n)
      all(str_detect(l, pats)) && (is.null(exclude) || !str_detect(l, exclude))
    })
  }

  question_of <- function(grid, sheet) {
    t <- grid$header_text[str_to_lower(trim(grid$header_text)) != str_to_lower(trim(sheet))]
    if (length(t)) t[1] else NULL
  }

  # fieldwork dates: from the cover if it gives a year, else with the year (or the dates) from the listing
  fieldwork <- function(fw, published_at, url) {
    fw_s <- value_text(fw)
    lt <- listing_dates() %>% filter(url == !!url) %>% slice_tail(n = 1)
    pub_year <- as.integer(str_sub(published_at, 1, 4))
    if (has_value(fw) && str_detect(fw_s, "\\b(19|20)\\d{2}\\b")) {
      list(d = parse_fieldwork(fw_s, default_year = pub_year), note = NULL)
    } else if (has_value(fw) && nrow(lt)) {
      list(d = parse_fieldwork(lt$fw, default_year = lt$year),
           note = sprintf("Cover gives '%s' with no year; year from the polling-tables listing ('%s', %d).", fw_s, lt$fw, lt$year))
    } else if (has_value(fw)) {
      list(d = parse_fieldwork(fw_s, default_year = pub_year),
           note = sprintf("Cover gives '%s' with no year and the file isn't on the polling-tables listing; year assumed.", fw_s))
    } else {
      if (!nrow(lt)) stop("no fieldwork dates in workbook or on the polling-tables page")
      list(d = parse_fieldwork(lt$fw, default_year = lt$year),
           note = sprintf("Fieldwork dates from the polling-tables listing ('%s'), not the workbook.", lt$fw))
    }
  }

  parse <- function(path, meta) {
    if (str_detect(basename_url(meta$url), EXCLUDE)) return(NULL)   # regional, hypothetical or special-topic VI
    wb <- xl_open(path); on.exit(xl_close(wb))
    sn <- wb$sheets
    hl <- find_sheet(sn, c("voting", "headline"))
    if (is.null(hl)) return(NULL)                                  # not a standard VI release
    has_cover <- !str_detect(sn[1], "(?i)likelihood|voting")
    cv <- if (has_cover) cover_lookup(xl_sheet(wb, sn[1])) else list(kv = list(), texts = character(0))
    kv <- cv$kv; texts <- cv$texts
    fw <- kv_first(kv, "fieldwork")
    f <- fieldwork(fw, meta$published_at, meta$url)
    d <- f$d
    if (is.null(d)) stop("no dates in fieldwork text")
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    pop <- kv_first(kv, "population")
    pop_s <- if (is.null(pop)) "" else value_text(pop)

    s_first <- find_sheet(sn, "^votingintention$") %||% find_sheet(sn, "voting.*raw") %||%
      find_sheet(sn, "voting", exclude = "headline|forced|squeeze|likely")
    plan <- tibble(sheet = c(find_sheet(sn, "likelihood") %||% NA, s_first %||% NA, find_sheet(sn, "voting.*likely") %||% NA,
                             find_sheet(sn, "forced|squeeze") %||% NA, hl),
                   stage = c("turnout", "vi_first", "vi_turnout_filtered", "vi_squeeze", "vi_headline_derived")) %>%
      filter(!is.na(sheet)) %>%
      mutate(order = row_number(),
             grid = map(sheet, ~ parse_grid(xl_sheet(wb, .x))))
    built <- pmap(plan, function(sheet, stage, order, grid) {
      rec <- grid_to_records(poll_id, sheet, stage, grid)
      list(question = list(poll_id = poll_id, question_ref = sheet, stage = stage,
                           wording = question_of(grid, sheet), base_text = NULL,
                           order_in_questionnaire = order, weight_name = grid$weight_name),
           options = rec$options, results = rec$results)
    })
    hl_grid <- plan$grid[[match("vi_headline_derived", plan$stage)]]
    ss <- kv_first(kv, "sample size")
    ssn <- if (is.null(ss)) NA else cell_num(if (is.character(ss)) "s" else if (is.logical(ss)) "b" else "f",
                                             value_text(ss), if (is.numeric(ss)) ss else NA)
    sd <- kv_first(kv, "sample detail")
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at,
      geography_sampled = if (!str_detect(pop_s, "GB") && str_detect(pop_s, "UK")) "UK" else "GB",
      sample_size_total = if (is.na(ssn) || trunc(ssn) == 0) NULL else as.integer(trunc(ssn)),
      sample_size_vi_unweighted = if (length(hl_grid$n_unweighted)) as.integer(trunc(hl_grid$n_unweighted[1])) else NULL,
      weighting_text = if (is.null(sd)) NULL else value_text(sd),
      turnout_text = find_text(texts, "^Turnout model"),
      dk_text = find_text(texts, "Undecided voters are asked"),
      headline_table_ref = hl, headline_definition_text = find_text(texts, "^Turnout model"),
      headline_method = "squeeze_plus_model",
      methodology_text = str_c(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (has_value(fw)) value_text(fw) else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER, notes = f$note)
    list(poll = poll, questions = map(built, "question"), options = concat(map(built, "options")),
         results = concat(map(built, "results")), headline = headline_records(poll_id, headline_from_grid(hl_grid)))
  }
  environment()
})
