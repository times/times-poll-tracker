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
    wp_items(~ sprintf(MEDIA, .x, since)) %>%
      keep(~ str_detect(.x$source_url, "(?i)City-AM.*UK.*\\.xlsx$")) %>%
      map(~ list(url = .x$source_url, page_url = "https://freshwaterstrategy.com/insights-media/", published_at = str_sub(.x$date, 1, 10)))
  }

  # the stage of each table in the VI chain, from its title
  stage_of <- function(q) {
    case_when(str_detect(q, "(?i)how likely") & str_detect(q, "(?i)vote") ~ "turnout",
              str_detect(q, "(?i)who would you vote for\\?( \\(GB only\\))?$") ~ "vi_first",
              str_detect(q, "(?i)Vote Intentions") & str_detect(q, "(?i)valid") ~ "vi_headline_derived",
              str_detect(q, "(?i)Vote Intentions") ~ "vi_intermediate")
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    if (!"Tables" %in% wb$sheets) return(NULL)
    ms <- wb$sheets[str_starts(str_to_lower(wb$sheets), "method")]
    texts <- if (length(ms)) sheet_cells(xl_sheet(wb, ms[1])) %>% keep(is.character) %>% map_chr(trim) else character(0)
    m <- method_facts(texts, meta$published_at)
    if (is.null(m)) return(NULL)
    poll_id <- sprintf("%s-%s", PID, iso(m$end))
    is_title <- function(S, i) i >= 2 && S$type[i - 1, 1] == "s" && S$str[i - 1, 1] == "Back to TOC" && S$type[i, 1] == "s"
    tables <- parse_stacked(xl_sheet(wb, "Tables"), is_title, headerless_total_col = 1)
    plan <- tibble(t = tables, q = trim(str_remove(map_chr(tables, "title"), "\\s+by CAM-FS CROSSBREAKS\\s*$"))) %>%
      mutate(stage = stage_of(q)) %>%
      filter(!is.na(stage)) %>%
      mutate(order = row_number(),
             ref = str_sub(str_replace_all(q, "\\W+", "_"), 1, 40) %>% str_remove_all("^_+|_+$"))
    if (!"vi_headline_derived" %in% plan$stage) return(NULL)
    built <- pmap(plan, function(t, q, stage, order, ref) {
      f <- t$texts[str_starts(str_to_lower(t$texts), "filter")]
      rec <- stacked_to_records(poll_id, ref, stage, t)
      list(question = list(poll_id = poll_id, question_ref = ref, stage = stage,
                           wording = if (stage %in% c("turnout", "vi_first")) q else NULL,
                           base_text = if (length(f)) f[1] else NULL, order_in_questionnaire = order),
           options = rec$options, results = rec$results)
    })
    # headline: the last 'VALID' table (shares summed over all of them, as before)
    hl <- which(plan$stage == "vi_headline_derived")
    H <- plan$t[[last(hl)]]
    filt <- built[[last(hl)]]$question$base_text
    shares <- option_shares(list_c(map(plan$t[hl], "options")))
    poll <- new_poll(
      PID, poll_id = poll_id, client = "City AM", commissioner_type = "media",
      fieldwork_start = iso(m$start), fieldwork_end = iso(m$end), fieldwork_text = m$fw,
      published_date = meta$published_at,
      geography_sampled = if (has_value(m$sample_text) && str_detect(m$sample_text, "UK")) "UK" else "GB",
      geography_vi_base = "GB", sample_size_total = m$n,
      sample_size_vi_unweighted = if (length(H$n_unweighted)) as.integer(trunc(H$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(H$n_weighted)) or_null(H$n_weighted[1]) else NULL,
      weighting_text = find_text(texts, "^Weighting"), turnout_text = filt,
      dk_text = find_text(texts, "^Voting Intention Adjustments"),
      headline_table_ref = plan$ref[last(hl)], headline_definition_text = filt, headline_method = "squeeze_then_exclude",
      methodology_text = str_c(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      raw_sha256 = meta$sha256, scraper = SCRAPER,
      notes = "Sample is UK adults; VI tables filtered to GB and 9-10/10 likelihood to vote.")
    list(poll = poll, questions = map(built, "question"), options = concat(map(built, "options")),
         results = concat(map(built, "results")), headline = headline_records(poll_id, shares))
  }
  environment()
})
