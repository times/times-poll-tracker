# Opinium / Observer weekly voting intention.
#
# Discovery: WordPress media API; tables files are named VI-YYYY-MM-DD-...xlsx. Questions are located
# through the workbook's Index sheet (code -> question text), so a change of question codes between
# waves doesn't break the parser.

opinium <- local({
  PID <- "opinium"
  SCRAPER <- "opinium@0.1"
  MEDIA <- str_c("https://www.opinium.com/wp-json/wp/v2/media?search=%s&per_page=100&page=%d",
                 "&after=%sT00:00:00&_fields=id,date,slug,source_url,post")
  POST <- "https://www.opinium.com/wp-json/wp/v2/posts/%s?_fields=link"
  ARCHIVE <- "https://www.opinium.com/polling-tables-archive/"

  # the release page a media file is attached to, if any
  post_link <- function(post) {
    if (!has_value(post)) return(NULL)
    tryCatch(resp_body_json(http_get(sprintf(POST, post)))$link, error = function(e) NULL)
  }

  # Observer VI tables are named VI-YYYY-MM-DD-..., Observer-VI-YYYY-MM-DD-... or Opinium-Observer-Tables-...;
  # parse() keeps only workbooks with a HeadlineVI sheet
  discover <- function(since) {
    c("VI-", "Observer") %>%
      map(function(q) wp_items(~ sprintf(MEDIA, utils::URLencode(q, reserved = TRUE), .x, since))) %>%
      concat() %>%
      keep(~ str_detect(.x$source_url, "(?i)/(VI-\\d{4}-\\d{2}-\\d{2}|Observer-VI-\\d{4}|Opinium-Observer)[^/]*\\.xlsx$")) %>%
      { .[!duplicated(map_chr(., "source_url"))] } %>%
      map(function(it) {
        page_url <- post_link(it$post)
        list(url = it$source_url, page_url = if (has_value(page_url)) page_url else ARCHIVE,
             published_at = str_sub(it$date, 1, 10))
      })
  }

  # the Index sheet: sheet name -> question text
  index_of <- function(wb) {
    if (!"Index" %in% wb$sheets) return(list())
    S <- xl_sheet(wb, "Index")
    rows <- filled_cells(S) %>%
      filter(n() >= 2, first(type) == "s", first(str) %in% wb$sheets, .by = row) %>%
      summarise(sheet = first(str), text = trim(nth(str, 2)), .by = row)
    reduce2(rows$sheet, rows$text, function(acc, sheet, text) { acc[[sheet]] <- text; acc }, .init = list())
  }

  parse <- function(path, meta) {
    wb <- xl_open(path); on.exit(xl_close(wb))
    idx <- index_of(wb)
    vi <- idx[str_detect(names(idx) %||% character(0), "^V\\d")]
    # the first VI sheet whose question matches
    find <- function(pat) {
      hit <- names(vi)[str_detect(as.character(unlist(vi)), regex(pat, ignore_case = TRUE))]
      if (length(hit)) hit[1] else NA_character_
    }
    hl_sheet <- if ("HeadlineVI" %in% wb$sheets) "HeadlineVI" else find("^headline vi")
    if (is.na(hl_sheet)) return(NULL)
    plan <- tibble(sheet = c(find("how likely .*vote|likelihood to vote"),
                             find("general election tomorrow, (for )?which party"),
                             find("vote for another party"),
                             find("if you had to choose|leaning|inclined|forced"),
                             hl_sheet),
                   stage = c("turnout", "vi_first", "vi_second_screen", "vi_squeeze", "vi_headline_derived")) %>%
      filter(!is.na(sheet))
    cover <- if ("FRONT PAGE" %in% wb$sheets) "FRONT PAGE" else wb$sheets[1]
    cv <- cover_lookup(xl_sheet(wb, cover)); kv <- cv$kv; texts <- cv$texts
    fd <- kv_get(kv, "field dates")
    d <- parse_fieldwork(value_text(fd), default_year = as.integer(str_sub(meta$published_at, 1, 4)))
    if (is.null(d)) stop(sprintf("no dates in %s", value_text(fd)))
    poll_id <- sprintf("%s-%s", PID, iso(d$end))
    sample <- if ("sample" %in% names(kv)) value_text(kv[["sample"]]) else ""

    # sheets that won't read as a grid are skipped, except the headline
    plan <- plan %>%
      mutate(grid = map2(sheet, stage, function(sheet, stage) {
        tryCatch(parse_grid(xl_sheet(wb, sheet)), error = function(e) if (stage == "vi_headline_derived") stop(e))
      })) %>%
      filter(!map_lgl(grid, is.null)) %>%
      mutate(order = row_number())
    built <- pmap(plan, function(sheet, stage, grid, order) {
      qline <- if (length(grid$header_text)) grid$header_text[1] else idx[[sheet]]
      wording <- trim(str_remove(qline %||% "", "^Q:\\s*[\\w ()]+\\.\\s*"))
      rec <- grid_to_records(poll_id, sheet, stage, grid)
      list(question = list(poll_id = poll_id, question_ref = sheet, stage = stage,
                           wording = if (stage == "vi_headline_derived" || wording == "") NULL else wording,
                           base_text = if (length(grid$bases)) grid$bases[[1]]$text else NULL,
                           order_in_questionnaire = order),
           options = rec$options, results = rec$results)
    })
    results <- concat(map(built, "results"))
    hl_grid <- plan$grid[[match("vi_headline_derived", plan$stage)]]
    ni <- keep(results, ~ .x$question_ref == hl_sheet && .x$break_label == "Northern Ireland")
    observer <- !is.null(find_text(texts, "Observer"))
    w <- kv_get(kv, "weighting")
    poll <- new_poll(
      PID, poll_id = poll_id, client = if (observer) "The Observer" else NULL,
      commissioner_type = if (observer) "media" else "self",
      fieldwork_start = iso(d$start), fieldwork_end = iso(d$end), published_date = meta$published_at,
      geography_sampled = if (str_detect(sample, "UK")) "UK" else "GB",
      geography_vi_base = if (!any(map_lgl(ni, ~ has_value(.x$n_unweighted_col)))) "GB" else "UK",
      sample_size_total = if (sample != "") as.integer(str_remove_all(str_split_i(trim(sample), "\\s", 1), "\\D")) else NULL,
      sample_size_vi_unweighted = if (length(hl_grid$n_unweighted)) as.integer(trunc(hl_grid$n_unweighted[1])) else NULL,
      sample_size_vi_weighted = if (length(hl_grid$n_weighted)) or_null(hl_grid$n_weighted[1]) else NULL,
      weighting_text = if (has_value(w)) value_text(w) else NULL,
      headline_table_ref = hl_sheet,
      headline_definition_text = if (length(hl_grid$bases)) hl_grid$bases[[1]]$text else NULL,
      headline_method = "exclude_dk",
      methodology_text = str_c(texts, collapse = "\n"), bpc_statement = find_text(texts, "British Polling Council"),
      source_page_url = meta$page_url, tables_url = meta$url, raw_file = meta$path,
      fieldwork_text = if (has_value(fd)) value_text(fd) else NULL,
      raw_sha256 = meta$sha256, scraper = SCRAPER)
    list(poll = poll, questions = map(built, "question"), options = concat(map(built, "options")),
         results = results, headline = headline_records(poll_id, headline_from_grid(hl_grid)))
  }
  environment()
})
