# Find Out Now weekly GB voting intention.
#
# Discovery: WordPress posts API on cms.findoutnow.co.uk, posts titled 'Voting intention: <date>' (MRP
# and commissioned posts are skipped); the post body links the 'Full data tables' xlsx. Since Nov 2026
# the API answers 401, so if it refuses, the public blog index (newest first) is read instead, and each
# post page gives its title, publication date ('20th Nov, 2026') and the xlsx link.

findoutnow <- local({
  PID <- "findoutnow"
  SCRAPER <- "findoutnow@0.1"
  BLOG <- "https://findoutnow.co.uk/blog/"
  MON <- c(jan = 1, feb = 2, mar = 3, apr = 4, may = 5, jun = 6, jul = 7, aug = 8, sep = 9, oct = 10, nov = 11, dec = 12)
  POSTS <- paste0("https://cms.findoutnow.co.uk/wp-json/wp/v2/posts?search=voting%%20intention&per_page=100",
                  "&page=%d&after=%sT00:00:00&_fields=id,date,slug,title,content")
  skip <- function(title) !grepl("(?i)^(westminster )?voting intention", title, perl = TRUE) ||
    grepl("(?i)mrp|scotland|scottish|wales|welsh", title, perl = TRUE)

  discover <- function(since) {
    tryCatch(discover_api(since), error = function(e) {
      if (!grepl("401|403", conditionMessage(e))) stop(e)
      cat("  findoutnow: posts API refused (401), reading the public blog instead\n")
      discover_blog(since)
    })
  }

  discover_blog <- function(since, max_old = 3) {
    idx <- resp_body_string(http_get(BLOG))
    slugs <- unique(regex_all('href="/blog/((?:westminster-)?voting-intention[^"/]*)/"', idx))
    old <- 0; out <- list()
    for (slug in slugs) {                              # newest first
      page <- paste0(BLOG, slug, "/")
      ph <- resp_body_string(http_get(page))
      h1 <- regmatches(ph, regexec('property="og:title" content="([^"]+)"', ph))[[1]]   # the first <h1> is the logo
      title <- if (length(h1)) py_strip(html_unescape(h1[2])) else slug
      d <- regmatches(ph, regexec(">\\s*(\\d{1,2})(?:st|nd|rd|th)?\\s+([A-Za-z]{3})[a-z]*,?\\s+(\\d{4})\\s*\\|", ph, perl = TRUE))[[1]]
      pub <- if (length(d) && tolower(d[3]) %in% names(MON)) sprintf("%s-%02d-%02d", d[4], MON[[tolower(d[3])]], as.integer(d[2])) else NULL
      if (!is.null(pub) && pub < since) {
        old <- old + 1
        if (old >= max_old) break                      # the index is newest first
        next
      }
      if (skip(title)) next
      links <- regex_all('href="([^"]+\\.xlsx)"', ph)
      if (!length(links)) { cat(sprintf("  findoutnow: no xlsx in post %s\n", slug)); next }
      out[[length(out) + 1]] <- list(url = links[1], page_url = page, published_at = pub, title = title)
    }
    out
  }

  discover_api <- function(since) {
    page <- 1; out <- list()
    repeat {
      r <- http_get(sprintf(POSTS, page, since))
      items <- tryCatch(resp_body_json(r), error = function(e) NULL)
      if (!is.list(items) || !length(items) || !is.null(names(items))) return(out)
      for (it in items) {
        title <- html_unescape(it$title$rendered)
        if (skip(title)) next
        links <- regex_all('href="([^"]+\\.xlsx)"', it$content$rendered)
        if (!length(links)) { cat(sprintf("  findoutnow: no xlsx in post %s\n", it$slug)); next }
        out[[length(out) + 1]] <- list(url = links[1], page_url = sprintf("https://findoutnow.co.uk/blog/%s/", it$slug),
                                       published_at = substr(it$date, 1, 10), title = title)
      }
      tp <- suppressWarnings(as.integer(resp_header(r, "X-WP-TotalPages"))); if (is.na(tp)) tp <- 1
      if (page >= tp) return(out)
      page <- page + 1
    }
  }

  SHEETS <- list(c("Turnout", "turnout"), c("Voting", "vi_first"), c("Squeeze", "vi_squeeze"),
                 c("Headline VI", "vi_headline_derived"))

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    sn <- wb$sheets
    names_ <- list(); for (n in sn) names_[[tolower(n)]] <- n
    if (is.null(names_[["headline vi"]])) return(NULL)
    cv <- cover_lookup(xl_sheet(wb, sn[1])); kv <- cv$kv; texts <- cv$texts
    fw <- kv_first(kv, "fieldwork")
    d <- parse_fieldwork(py_str_value(fw), default_year = as.integer(substr(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", py_str_value(fw)))
    variant <- grepl("(?i)restore", basename_url(meta$url), perl = TRUE)
    poll_id <- paste0(sprintf("%s-%s", PID, iso(d$end)), if (variant) "-rbprompt" else "")
    pop <- kv_first(kv, "population"); pop_s <- if (py_truthy(pop)) py_str_value(pop) else ""
    questions <- list(); options <- list(); results <- list(); headline <- list(); hl_grid <- NULL
    order <- 0L
    for (s in SHEETS) {
      name <- names_[[tolower(s[1])]]; stage <- s[2]
      if (is.null(name)) next
      order <- order + 1L
      g <- parse_grid(xl_sheet(wb, name))
      ht <- g$header_text[!(tolower(g$header_text) %in% c(tolower(name), "likelihood to vote", "squeeze question"))]
      questions[[length(questions) + 1]] <- list(
        poll_id = poll_id, question_ref = name, stage = stage,
        wording = if (length(ht) && stage != "vi_headline_derived") ht[1] else NULL,
        base_text = if (length(ht) && stage == "vi_headline_derived") ht[1] else NULL,
        order_in_questionnaire = order)
      rec <- grid_to_records(poll_id, name, stage, g)
      options <- c(options, rec$options); results <- c(results, rec$results)
      if (stage == "vi_headline_derived") { hl_grid <- g; headline <- headline_from_grid(g) }
    }
    first_str <- function(prefix) { v <- kv_first(kv, prefix); if (is.null(v)) NULL else py_str_value(v) }
    hd <- Filter(function(q) q$stage == "vi_headline_derived", questions)
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at,
      geography_sampled = if (grepl("GB", pop_s, fixed = TRUE)) "GB" else "UK",
      panel_provider = "Pick My Postcode",
      sample_size_total = int_or_null(kv_get(kv, "sample size")),
      sample_size_vi_weighted = if (!is.null(hl_grid) && length(hl_grid$n_weighted)) pyround(hl_grid$n_weighted[1], 1) else NULL,
      weighting_text = first_str("sample detail"),
      turnout_text = first_str("voting intention methodology"),
      dk_text = first_str("voting intention methodology"),
      headline_table_ref = "Headline VI",
      headline_definition_text = if (length(hd)) hd[[1]]$base_text else NULL,
      headline_method = "squeeze_then_exclude",
      methodology_text = paste(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (py_truthy(fw)) py_str_value(fw) else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = if (variant) paste("Experimental variant: same method as the weekly tracker but Restore Britain and Your Party",
                                 "are named options. Separate series; not a second weekly poll.")
              else "Restore Britain is not a named option; it sits inside 'Other'.")
    poll$series <- if (variant) "findoutnow_rb_prompted" else "findoutnow"
    list(poll = poll, questions = questions, options = options, results = results,
         headline = lapply(names(headline), function(k) list(poll_id = poll_id, party_code = k, pct_from_tables = headline[[k]])))
  }
  environment()
})
