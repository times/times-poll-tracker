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
    c("the-i", "for-the-i", "i-paper", "omni", "voting-intention") %>%
      map(function(q) wp_items(~ sprintf(MEDIA, q, .x, since))) %>%
      concat() %>%
      keep(~ str_ends(str_to_lower(.x$source_url), ".xlsx") && str_detect(.x$source_url, "(?i)omni|the-i|voting")) %>%
      { .[!duplicated(map_chr(., "source_url"))] } %>%
      map(~ list(url = .x$source_url, page_url = "https://bmgresearch.com/news/", published_at = str_sub(.x$date, 1, 10)))
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!"Tables" %in% wb$sheets) return(NULL)
    msheet <- coalesce(wb$sheets[str_starts(str_to_lower(wb$sheets), "method")][1], wb$sheets[1])
    texts <- sheet_cells(xl_sheet(wb, msheet)) %>%
      keep(is.character) %>%
      map_chr(trim)
    m <- method_facts(texts, meta$published_at)
    if (is.null(m)) return(NULL)
    geo <- if (has_value(m$sample_text) && !str_detect(m$sample_text, "GB") && str_detect(m$sample_text, "UK")) "UK" else "GB"
    poll_id <- sprintf("%s-%s", PID, iso(m$end))

    # each table's question (its 'Code: wording' line) and base text
    tables <- xl_sheet(wb, "Tables") %>%
      parse_stacked(function(S, i) ncol(S$type) > 1 && S$type[i, 2] == "s" && str_detect(trim(S$str[i, 2]), "^Table \\d+$")) %>%
      map(function(t) {
        b <- t$texts[str_starts(str_to_lower(t$texts), "base")]
        t$question <- coalesce(t$texts[str_detect(t$texts, "^\\w+: ")][1], t$title)
        t["base"] <- list(if (length(b)) trim(str_replace_all(b[1], fixed(" "), " ")) else NULL)
        t
      })
    vi <- which(map_lgl(tables, ~ str_detect(.x$question, "^WouldVoteToday(Revised)?:")))
    if (!length(vi)) return(NULL)
    # headline: the VI table with don't-knows removed, else the last VI table
    removed <- keep(vi, ~ !is.null(tables[[.x]]$base) && str_detect(str_to_lower(tables[[.x]]$base), "removed"))
    hl <- if (length(removed)) removed[1] else last(vi)
    plan <- tibble(k = seq_along(tables), q = map_chr(tables, "question")) %>%
      mutate(turnout_q = str_detect(q, regex("^BMG_LHV|likely would you be to vote", ignore_case = TRUE)),
             stage = case_when(turnout_q & k == which(turnout_q)[1] ~ "turnout",
                               k == hl ~ "vi_headline_derived",
                               str_starts(q, "WouldVoteTodayUnsure") ~ "vi_squeeze",
                               k %in% vi ~ "vi")) %>%
      filter(!is.na(stage)) %>%
      mutate(stage = if_else(stage == "vi", if_else(cumsum(stage == "vi") == 1, "vi_first", "vi_intermediate"), stage),
             order = row_number())
    built <- pmap(plan, function(k, stage, order, ...) {
      t <- tables[[k]]
      code <- coalesce(str_extract(t$question, "(?s)^.*?(?=: )"), t$question)
      wording <- if (str_detect(t$question, fixed(": "))) str_remove(t$question, "(?s)^.*?: ") else ""
      ref <- str_c(str_remove_all(t$title, fixed(" ")), "_", code)   # e.g. Table7_WouldVoteTodayRevised
      rec <- stacked_to_records(poll_id, ref, stage, t)
      list(question = list(poll_id = poll_id, question_ref = ref, stage = stage, wording = trim(wording),
                           base_text = t$base, order_in_questionnaire = order),
           options = rec$options, results = rec$results)
    })
    questions <- map(built, "question")
    H <- tables[[hl]]
    poll <- new_poll(
      PID, poll_id = poll_id, client = "The i Paper", commissioner_type = "media",
      fieldwork_start = iso(m$start), fieldwork_end = iso(m$end), fieldwork_text = m$fw,
      published_date = meta$published_at, geography_sampled = geo, geography_vi_base = geo,
      sample_size_total = m$n,
      sample_size_vi_unweighted = if (length(H$n_unweighted)) as.integer(trunc(H$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(H$n_weighted)) or_null(H$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Weighting"),
      turnout_text = NULL, dk_text = find_text(texts, "^Voting Intention Adjustments"),
      headline_table_ref = questions[[match("vi_headline_derived", plan$stage)]]$question_ref,
      headline_definition_text = H$base, headline_method = "squeeze_then_past_vote",
      methodology_text = str_c(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = find_text(texts, "^Electoral Registration Adjustment"))
    list(poll = poll, questions = questions, options = concat(map(built, "options")),
         results = concat(map(built, "results")), headline = headline_records(poll_id, option_shares(H$options)))
  }
  environment()
})
