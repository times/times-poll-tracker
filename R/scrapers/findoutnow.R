# Find Out Now weekly GB voting intention.
#
# Discovery: WordPress posts API on cms.findoutnow.co.uk, posts titled 'Voting intention: <date>' (MRP
# and commissioned posts are skipped); the post body links the 'Full data tables' xlsx. Since Nov 2026
# the API answers 401, so if it refuses, the public blog index (newest first) is read instead, and each
# post page gives its title, publication date ('20th Nov, 2026') and the xlsx link.
# The blog index can go weeks without being rebuilt, so tables cited on Wikipedia are added to it.

findoutnow <- local({
  PID <- "findoutnow"
  SCRAPER <- "findoutnow@0.1"
  BLOG <- "https://findoutnow.co.uk/blog/"
  WIKI <- "https://en.wikipedia.org/wiki/Opinion_polling_for_the_next_United_Kingdom_general_election"
  MON <- c(jan = 1, feb = 2, mar = 3, apr = 4, may = 5, jun = 6, jul = 7, aug = 8, sep = 9, oct = 10, nov = 11, dec = 12)
  POSTS <- str_c("https://cms.findoutnow.co.uk/wp-json/wp/v2/posts?search=voting%%20intention&per_page=100",
                 "&page=%d&after=%sT00:00:00&_fields=id,date,slug,title,content")
  skip <- function(title) !str_detect(title, "(?i)^(westminster )?voting intention") ||
    str_detect(title, "(?i)mrp|scotland|scottish|wales|welsh")

  discover <- function(since) {
    tryCatch(discover_api(since), error = function(e) {
      if (!str_detect(conditionMessage(e), "401|403")) stop(e)
      cat("  findoutnow: posts API refused (401), reading the public blog instead\n")
      posts <- discover_blog(since)
      c(posts, discover_cited(since, map_chr(posts, "url")))
    })
  }

  # weekly tables cited on Wikipedia that the blog doesn't list yet, dated by when the file was last changed
  discover_cited <- function(since, known) {
    w <- tryCatch(resp_body_string(http_get(WIKI)), error = function(e) {
      cat("  findoutnow: could not read Wikipedia's poll list; using the blog alone\n")
      ""
    })
    str_extract_all(w, 'https://cms\\.findoutnow\\.co\\.uk/app/uploads/\\d{4}/\\d{2}/[^"\\s<>/]*VI-Find-Out-Now\\.xlsx')[[1]] %>%
      unique() %>%
      discard(~ .x %in% known) %>%
      keep(~ str_replace(str_match(.x, "/(\\d{4}/\\d{2})/")[, 2], "/", "-") >= str_sub(since, 1, 7)) %>%
      map(~ list(url = .x, page_url = str_c(WIKI, " (citation)"),
                 published_at = iso(as.Date(curl::parse_date(httr2::resp_header(http_get(.x), "last-modified")))),
                 title = basename_url(.x))) %>%
      discard(~ .x$published_at < since)
  }

  # the public blog: each post page gives title, date and xlsx link. The index is newest first, so stop
  # after max_old posts older than since (pages are fetched one at a time for that reason)
  discover_blog <- function(since, max_old = 3) {
    slugs <- resp_body_string(http_get(BLOG)) %>%
      regex_all('href="/blog/((?:westminster-)?voting-intention[^"/]*)/"', .) %>%
      unique()
    old <- 0; out <- list()
    for (slug in slugs) {
      page <- str_c(BLOG, slug, "/")
      ph <- resp_body_string(http_get(page))
      og <- str_match(ph, 'property="og:title" content="([^"]+)"')[, 2]    # the first <h1> is the logo
      title <- if (!is.na(og)) trim(html_unescape(og)) else slug
      d <- str_match(ph, ">\\s*(\\d{1,2})(?:st|nd|rd|th)?\\s+([A-Za-z]{3})[a-z]*,?\\s+(\\d{4})\\s*\\|")
      pub <- if (!is.na(d[1]) && str_to_lower(d[3]) %in% names(MON)) sprintf("%s-%02d-%02d", d[4], MON[[str_to_lower(d[3])]], as.integer(d[2]))
      if (!is.null(pub) && pub < since) {
        old <- old + 1
        if (old >= max_old) break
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
    wp_items(~ sprintf(POSTS, .x, since)) %>%
      map(function(it) {
        title <- html_unescape(it$title$rendered)
        if (skip(title)) return(NULL)
        links <- regex_all('href="([^"]+\\.xlsx)"', it$content$rendered)
        if (!length(links)) { cat(sprintf("  findoutnow: no xlsx in post %s\n", it$slug)); return(NULL) }
        list(url = links[1], page_url = sprintf("https://findoutnow.co.uk/blog/%s/", it$slug),
             published_at = str_sub(it$date, 1, 10), title = title)
      }) %>%
      compact()
  }

  SHEETS <- tribble(
    ~label,         ~stage,
    "Turnout",      "turnout",
    "Voting",       "vi_first",
    "Squeeze",      "vi_squeeze",
    "Headline VI",  "vi_headline_derived")

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    sheet_named <- function(x) last(wb$sheets[str_to_lower(wb$sheets) == str_to_lower(x)])   # case ignored
    if (is.na(sheet_named("headline vi"))) return(NULL)
    cv <- cover_lookup(xl_sheet(wb, wb$sheets[1])); kv <- cv$kv; texts <- cv$texts
    fw <- kv_first(kv, "fieldwork")
    d <- parse_fieldwork(value_text(fw), default_year = as.integer(str_sub(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", value_text(fw)))
    variant <- str_detect(basename_url(meta$url), "(?i)restore")
    poll_id <- str_c(sprintf("%s-%s", PID, iso(d$end)), if (variant) "-rbprompt" else "")
    pop <- kv_first(kv, "population")
    pop_s <- if (has_value(pop)) value_text(pop) else ""
    plan <- SHEETS %>%
      mutate(sheet = map_chr(label, sheet_named)) %>%
      filter(!is.na(sheet)) %>%
      mutate(order = row_number())
    built <- pmap(plan, function(label, stage, sheet, order) {
      g <- parse_grid(xl_sheet(wb, sheet))
      ht <- g$header_text[!str_to_lower(g$header_text) %in% c(str_to_lower(sheet), "likelihood to vote", "squeeze question")]
      rec <- grid_to_records(poll_id, sheet, stage, g)
      list(question = list(poll_id = poll_id, question_ref = sheet, stage = stage,
                           wording = if (length(ht) && stage != "vi_headline_derived") ht[1] else NULL,
                           base_text = if (length(ht) && stage == "vi_headline_derived") ht[1] else NULL,
                           order_in_questionnaire = order),
           options = rec$options, results = rec$results, grid = g)
    })
    hl <- built[[match("vi_headline_derived", plan$stage)]]
    hl_grid <- hl$grid
    first_str <- function(prefix) { v <- kv_first(kv, prefix); if (is.null(v)) NULL else value_text(v) }
    poll <- new_poll(
      PID, poll_id = poll_id, fieldwork_start = iso(d$start), fieldwork_end = iso(d$end),
      published_date = meta$published_at,
      geography_sampled = if (str_detect(pop_s, "GB")) "GB" else "UK",
      panel_provider = "Pick My Postcode",
      sample_size_total = int_or_null(kv_get(kv, "sample size")),
      sample_size_vi_weighted = if (length(hl_grid$n_weighted)) round_to(hl_grid$n_weighted[1], 1) else NULL,
      weighting_text = first_str("sample detail"),
      turnout_text = first_str("voting intention methodology"),
      dk_text = first_str("voting intention methodology"),
      headline_table_ref = "Headline VI",
      headline_definition_text = hl$question$base_text,
      headline_method = "squeeze_then_exclude",
      methodology_text = str_c(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (has_value(fw)) value_text(fw) else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = if (variant) str_c("Experimental variant: same method as the weekly tracker but Restore Britain and Your Party ",
                                 "are named options. Separate series; not a second weekly poll.")
              else "Restore Britain is not a named option; it sits inside 'Other'.")
    poll$series <- if (variant) "findoutnow_rb_prompted" else "findoutnow"
    list(poll = poll, questions = map(built, "question"), options = concat(map(built, "options")),
         results = concat(map(built, "results")), headline = headline_records(poll_id, headline_from_grid(hl_grid)))
  }
  environment()
})
